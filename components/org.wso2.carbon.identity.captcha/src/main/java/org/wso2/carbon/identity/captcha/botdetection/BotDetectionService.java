/*
 * Copyright (c) 2026, WSO2 LLC. (http://www.wso2.com).
 *
 * WSO2 LLC. licenses this file to you under the Apache License,
 * Version 2.0 (the "License"); you may not use this file except
 * in compliance with the License.
 * You may obtain a copy of the License at
 *
 * http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing,
 * software distributed under the License is distributed on an
 * "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
 * KIND, either express or implied.  See the License for the
 * specific language governing permissions and limitations
 * under the License.
 */

package org.wso2.carbon.identity.captcha.botdetection;

import org.apache.commons.lang.StringUtils;
import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;
import org.wso2.carbon.identity.application.authentication.framework.context.AuthenticationContext;
import org.wso2.carbon.identity.application.authentication.framework.util.FrameworkUtils;
import org.wso2.carbon.identity.application.common.model.Property;
import org.wso2.carbon.identity.base.IdentityRuntimeException;
import org.wso2.carbon.identity.captcha.internal.CaptchaDataHolder;
import org.wso2.carbon.identity.captcha.util.CaptchaConstants;
import org.wso2.carbon.identity.captcha.util.CaptchaUtil;
import org.wso2.carbon.identity.core.context.IdentityContext;
import org.wso2.carbon.identity.core.context.model.Header;
import org.wso2.carbon.identity.core.context.model.Request;
import org.wso2.carbon.identity.core.util.IdentityUtil;
import org.wso2.carbon.identity.governance.IdentityGovernanceException;
import org.wso2.carbon.identity.governance.IdentityGovernanceService;

import java.util.List;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import javax.servlet.http.HttpServletRequest;

/**
 * Entry point the captcha hook points use to ask the configured {@link BotDetectionDecisionProvider} whether a request
 * needs a captcha. Applies the failure policy, so callers always get a decision.
 */
public class BotDetectionService {

    private static final Log log = LogFactory.getLog(BotDetectionService.class);
    private static final BotDetectionService INSTANCE = new BotDetectionService();

    /** Context property holding the stored decision (an {@link BotDetectionDecision.Action} name). */
    public static final String DECISION_PROPERTY = "botDetection.decision";
    /** Context property set to "true" once the user passed the captcha in this session or flow. */
    public static final String CAPTCHA_PASSED_PROPERTY = "botDetection.captchaPassed";
    /** Context property holding the provider's reference for the stored decision, sent back on verify. */
    public static final String REFERENCE_PROPERTY = "botDetection.reference";

    private static final String USER_AGENT_HEADER = "User-Agent";
    private static final String SSO_LOGIN_ENABLE_ALWAYS = CaptchaConstants.SSO_LOGIN_RECAPTCHA_CONNECTOR_NAME +
            CaptchaConstants.ReCaptchaConnectorPropertySuffixes.ENABLE_ALWAYS;
    private static final String SSO_LOGIN_ENABLE = CaptchaConstants.SSO_LOGIN_RECAPTCHA_CONNECTOR_NAME +
            CaptchaConstants.ReCaptchaConnectorPropertySuffixes.ENABLE;

    private final Set<String> initialisedProviders = ConcurrentHashMap.newKeySet();

    private BotDetectionService() {

    }

    public static BotDetectionService getInstance() {

        return INSTANCE;
    }

    /**
     * @return True if bot detection is enabled with a provider. When false, hook points keep today's rule.
     */
    public boolean isEnabled() {

        return getConfig().isEnabled();
    }

    public BotDetectionConfig getConfig() {

        return CaptchaDataHolder.getInstance().getBotDetectionConfig();
    }

    /**
     * Ask the configured provider for a decision. Never throws: if the provider is missing, fails or answers
     * nothing, the configured failure policy ({@code on_error}, default captcha) is returned.
     *
     * @param request Request details.
     * @return Decision.
     */
    public BotDetectionDecision getDecision(BotDetectionRequest request) {

        BotDetectionConfig config = getConfig();
        if (!config.isEnabled()) {
            return BotDetectionDecision.of(BotDetectionDecision.Action.ALLOW);
        }

        BotDetectionDecisionProvider provider =
                CaptchaDataHolder.getInstance().getBotDetectionDecisionProvider(config.getProviderName());
        if (provider == null) {
            log.warn("Bot detection provider '" + config.getProviderName() + "' is not available. Applying the " +
                    "failure policy (" + config.getOnError() + ") for " + request);
            return failureDecision(config);
        }

        try {
            initialise(provider, config);
            BotDetectionDecision decision = provider.decide(request);
            if (decision == null) {
                log.warn("Bot detection provider '" + provider.getName() + "' returned no decision. Applying the " +
                        "failure policy (" + config.getOnError() + ") for " + request);
                return failureDecision(config);
            }
            if (log.isDebugEnabled()) {
                log.debug("Bot detection decision " + decision + " from provider '" + provider.getName() +
                        "' for " + request);
            }
            return decision;
        } catch (BotDetectionException | RuntimeException e) {
            log.warn("Bot detection provider '" + provider.getName() + "' failed: " + e.getMessage() +
                    ". Applying the failure policy (" + config.getOnError() + ") for " + request);
            if (log.isDebugEnabled()) {
                log.debug("Bot detection provider failure.", e);
            }
            return failureDecision(config);
        }
    }

    /**
     * Decision for a login session: the stored one, or the provider's answer the first time, which is then stored
     * in the authentication context. A session that already passed the captcha gets ALLOW.
     *
     * @param request        Current HTTP request.
     * @param sessionDataKey sessionDataKey of the login session.
     * @param username       Username, if known.
     * @return The action, or null when bot detection doesn't apply: it is disabled, the session is unknown, or
     * the organization hasn't turned on reCaptcha for login. Callers then keep today's rule.
     */
    public BotDetectionDecision.Action getLoginAction(HttpServletRequest request, String sessionDataKey,
                                                      String username) {

        if (!isEnabled() || StringUtils.isBlank(sessionDataKey)) {
            return null;
        }
        AuthenticationContext context = FrameworkUtils.getAuthenticationContextFromCache(sessionDataKey);
        if (CaptchaUtil.isLoginCaptchaSkipped(context)) {
            return BotDetectionDecision.Action.ALLOW;
        }
        if (context == null || !isLoginProtected(getTenant(context))) {
            return null;
        }
        if (CaptchaConstants.TRUE.equals(context.getProperty(CAPTCHA_PASSED_PROPERTY))) {
            return BotDetectionDecision.Action.ALLOW;
        }

        Object stored = context.getProperty(DECISION_PROPERTY);
        if (stored != null) {
            return BotDetectionDecision.Action.fromValue(stored.toString());
        }

        BotDetectionDecision decision = getDecision(buildRequest(request, BotDetectionRequest.FLOW_TYPE_LOGIN,
                sessionDataKey, getTenant(context), context.getServiceProviderName(), username));
        context.setProperty(DECISION_PROPERTY, decision.getAction().name());
        if (decision.getReference() != null) {
            context.setProperty(REFERENCE_PROPERTY, decision.getReference());
        }
        FrameworkUtils.addAuthenticationContextToCache(sessionDataKey, context);
        if (log.isDebugEnabled()) {
            log.debug("Stored bot detection decision " + decision + " for login session " + sessionDataKey);
        }
        return decision.getAction();
    }

    /**
     * Verify a captcha token through the configured provider.
     *
     * @param request Request details, with the token and the decision's reference set.
     * @return TRUE if the provider accepted the token, FALSE if it rejected it (or failed and {@code on_verify_error}
     * isn't "allow"), or null when bot detection is off or the provider doesn't verify tokens, in which case IS
     * verifies the token with Google as before.
     */
    public Boolean verify(BotDetectionRequest request) {

        BotDetectionConfig config = getConfig();
        if (!config.isEnabled()) {
            return null;
        }
        BotDetectionDecisionProvider provider =
                CaptchaDataHolder.getInstance().getBotDetectionDecisionProvider(config.getProviderName());
        if (provider == null) {
            log.warn("Bot detection provider '" + config.getProviderName() + "' is not available to verify the " +
                    "captcha token for " + request + ". " + (config.isAllowOnVerifyError() ? "Allowing" : "Rejecting") +
                    " the submit.");
            return config.isAllowOnVerifyError();
        }
        try {
            initialise(provider, config);
            BotDetectionDecision result = provider.verify(request);
            if (result == null) {
                return null;
            }
            boolean valid = result.getAction() == BotDetectionDecision.Action.ALLOW;
            if (log.isDebugEnabled()) {
                log.debug("Captcha token " + (valid ? "accepted" : "rejected") + " by bot detection provider '" +
                        provider.getName() + "' for " + request);
            }
            return valid;
        } catch (BotDetectionException | RuntimeException e) {
            log.warn("Bot detection provider '" + provider.getName() + "' failed to verify the captcha token: " +
                    e.getMessage() + ". " + (config.isAllowOnVerifyError() ? "Allowing" : "Rejecting") +
                    " the submit for " + request);
            if (log.isDebugEnabled()) {
                log.debug("Bot detection verification failure.", e);
            }
            return config.isAllowOnVerifyError();
        }
    }

    /**
     * Check a captcha token through the configured provider, for callers that have no decision to refer to. Client
     * details come from the thread's identity context.
     *
     * @param token Captcha token.
     * @return TRUE or FALSE from the provider (or from {@code on_verify_error} if it fails), or null when bot
     * detection is off or the provider doesn't validate tokens, in which case IS checks the token with Google.
     */
    public Boolean validateToken(String token) {

        BotDetectionConfig config = getConfig();
        if (!config.isEnabled()) {
            return null;
        }
        BotDetectionRequest request = buildRequestFromIdentityContext(null, null, null, null).setCaptchaToken(token);
        BotDetectionDecisionProvider provider =
                CaptchaDataHolder.getInstance().getBotDetectionDecisionProvider(config.getProviderName());
        if (provider == null) {
            log.warn("Bot detection provider '" + config.getProviderName() + "' is not available to validate a " +
                    "captcha token. " + (config.isAllowOnVerifyError() ? "Allowing" : "Rejecting") + " it.");
            return config.isAllowOnVerifyError();
        }
        try {
            initialise(provider, config);
            Boolean valid = provider.validateToken(request);
            if (valid != null && log.isDebugEnabled()) {
                log.debug("Captcha token " + (valid ? "accepted" : "rejected") + " by bot detection provider '" +
                        provider.getName() + "' for " + request);
            }
            return valid;
        } catch (BotDetectionException | RuntimeException e) {
            log.warn("Bot detection provider '" + provider.getName() + "' failed to validate a captcha token: " +
                    e.getMessage() + ". " + (config.isAllowOnVerifyError() ? "Allowing" : "Rejecting") + " it for " +
                    request);
            if (log.isDebugEnabled()) {
                log.debug("Bot detection token validation failure.", e);
            }
            return config.isAllowOnVerifyError();
        }
    }

    /**
     * Verify the captcha token posted with a login form.
     *
     * @param request        Submit request.
     * @param sessionDataKey sessionDataKey of the login session.
     * @param username       Username, if known.
     * @param token          The g-recaptcha-response value.
     * @return As {@link #verify(BotDetectionRequest)}.
     */
    public Boolean verifyLoginCaptcha(HttpServletRequest request, String sessionDataKey, String username,
                                      String token) {

        if (!isEnabled()) {
            return null;
        }
        AuthenticationContext context = StringUtils.isBlank(sessionDataKey) ? null :
                FrameworkUtils.getAuthenticationContextFromCache(sessionDataKey);
        String tenant = context == null ? null : getTenant(context);
        String application = context == null ? null : context.getServiceProviderName();
        Object reference = context == null ? null : context.getProperty(REFERENCE_PROPERTY);
        BotDetectionRequest botDetectionRequest = buildRequest(request, BotDetectionRequest.FLOW_TYPE_LOGIN,
                sessionDataKey, tenant, application, username)
                .setCaptchaToken(token)
                .setReference(reference == null ? null : reference.toString());
        return verify(botDetectionRequest);
    }

    /**
     * Record that the user passed the captcha in this login session, so later steps aren't challenged again.
     *
     * @param sessionDataKey sessionDataKey of the login session.
     */
    public void markLoginCaptchaPassed(String sessionDataKey) {

        if (StringUtils.isBlank(sessionDataKey)) {
            return;
        }
        AuthenticationContext context = FrameworkUtils.getAuthenticationContextFromCache(sessionDataKey);
        if (context != null) {
            context.setProperty(CAPTCHA_PASSED_PROPERTY, CaptchaConstants.TRUE);
            FrameworkUtils.addAuthenticationContextToCache(sessionDataKey, context);
        }
    }

    /**
     * Login is protected when the organization turned on either SSO login reCaptcha switch, or reCaptcha is
     * forcefully enabled for all tenants.
     *
     * @param tenantDomain Tenant domain.
     * @return True if login is protected.
     */
    public boolean isLoginProtected(String tenantDomain) {

        if (CaptchaDataHolder.getInstance().isForcefullyEnabledRecaptchaForAllTenants()) {
            return true;
        }
        IdentityGovernanceService governanceService = CaptchaDataHolder.getInstance().getIdentityGovernanceService();
        if (StringUtils.isBlank(tenantDomain) || governanceService == null) {
            return false;
        }
        try {
            Property[] configs = governanceService.getConfiguration(
                    new String[]{SSO_LOGIN_ENABLE_ALWAYS, SSO_LOGIN_ENABLE}, tenantDomain);
            if (configs == null) {
                return false;
            }
            for (Property property : configs) {
                if (property != null && Boolean.parseBoolean(property.getValue())) {
                    return true;
                }
            }
            return false;
        } catch (IdentityGovernanceException | IdentityRuntimeException e) {
            if (log.isDebugEnabled()) {
                log.debug("Unable to load the SSO login reCaptcha configuration for tenant " + tenantDomain, e);
            }
            return false;
        }
    }

    private static String getTenant(AuthenticationContext context) {

        return StringUtils.isNotBlank(context.getLoginTenantDomain()) ? context.getLoginTenantDomain() :
                context.getTenantDomain();
    }

    /**
     * Build a request from a servlet request, used by the login hook points.
     *
     * @param httpRequest  Current HTTP request.
     * @param flowType     Flow type.
     * @param sessionId    sessionDataKey.
     * @param tenantDomain Tenant domain.
     * @param application  Application name, if known.
     * @param username     Username, if known. Dropped unless {@code send_username} is enabled.
     * @return Bot detection request.
     */
    public BotDetectionRequest buildRequest(HttpServletRequest httpRequest, String flowType, String sessionId,
                                            String tenantDomain, String application, String username) {

        BotDetectionConfig config = getConfig();
        return new BotDetectionRequest()
                .setFlowType(flowType)
                .setSessionId(sessionId)
                .setTenantDomain(tenantDomain)
                .setApplication(application)
                .setClientIp(IdentityUtil.getClientIpAddress(httpRequest))
                .setUserAgent(httpRequest.getHeader(USER_AGENT_HEADER))
                .setCorrelationId(httpRequest.getHeader(config.getCorrelationHeader()))
                .setRequestPath(httpRequest.getRequestURI())
                .setUsername(config.isSendUsername() ? StringUtils.trimToNull(username) : null);
    }

    /**
     * Build a request from the thread's identity context, used by flow listeners, which don't get the
     * HTTP request.
     *
     * @param flowType     Flow type.
     * @param flowId       Flow ID.
     * @param tenantDomain Tenant domain.
     * @param application  Application ID, if known.
     * @return Bot detection request.
     */
    public BotDetectionRequest buildRequestFromIdentityContext(String flowType, String flowId, String tenantDomain,
                                                               String application) {

        BotDetectionRequest botDetectionRequest = new BotDetectionRequest()
                .setFlowType(flowType)
                .setSessionId(flowId)
                .setTenantDomain(tenantDomain)
                .setApplication(application);

        IdentityContext identityContext = IdentityContext.getThreadLocalIdentityContext();
        Request request = identityContext == null ? null : identityContext.getRequest();
        if (request == null) {
            if (log.isDebugEnabled()) {
                log.debug("No request in the identity context for flow " + flowId +
                        ". Sending the bot detection request without client details.");
            }
            return botDetectionRequest;
        }
        return botDetectionRequest
                .setClientIp(request.getIpAddress())
                .setUserAgent(getHeader(request.getHeaders(), USER_AGENT_HEADER))
                .setCorrelationId(getHeader(request.getHeaders(), getConfig().getCorrelationHeader()));
    }

    /**
     * @return Page shown instead of a blocked login.
     */
    public String getAccessDeniedPage() {

        return CaptchaUtil.getErrorPage("Access denied",
                "Your request could not be processed. Please contact your administrator.");
    }

    private void initialise(BotDetectionDecisionProvider provider, BotDetectionConfig config) {

        if (initialisedProviders.contains(provider.getName())) {
            return;
        }
        synchronized (this) {
            if (!initialisedProviders.contains(provider.getName())) {
                provider.init(config.getProviderProperties());
                initialisedProviders.add(provider.getName());
            }
        }
    }

    /**
     * Forget that a provider was initialised, so a re-registered provider is initialised again.
     *
     * @param providerName Provider name.
     */
    public void resetProvider(String providerName) {

        initialisedProviders.remove(providerName);
    }

    private static BotDetectionDecision failureDecision(BotDetectionConfig config) {

        return new BotDetectionDecision(config.getOnError(), "on_error");
    }

    private static String getHeader(List<Header> headers, String name) {

        if (headers == null || StringUtils.isBlank(name)) {
            return null;
        }
        for (Header header : headers) {
            if (header != null && name.equalsIgnoreCase(header.getName()) && header.getValue() != null &&
                    !header.getValue().isEmpty()) {
                return header.getValue().get(0);
            }
        }
        return null;
    }
}
