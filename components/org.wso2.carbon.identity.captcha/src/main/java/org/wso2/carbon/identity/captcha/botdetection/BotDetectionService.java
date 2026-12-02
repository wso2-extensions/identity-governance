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
import org.wso2.carbon.identity.core.util.IdentityTenantUtil;
import org.wso2.carbon.identity.core.util.IdentityUtil;
import org.wso2.carbon.identity.governance.IdentityGovernanceException;
import org.wso2.carbon.identity.governance.IdentityGovernanceService;

import java.util.Collections;
import java.util.Enumeration;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import javax.servlet.http.HttpServletRequest;

/**
 * Entry point the captcha hook points use to ask an organization's bot challenge service whether a request needs
 * a captcha, and to have it verify captcha tokens. Applies the organization's failure policies, so callers always
 * get an answer when the service is on.
 * <p>
 * Order of checks for a login: the organization protects login with reCAPTCHA (otherwise nothing happens); the
 * application's script didn't call skipLoginCaptcha (otherwise no captcha); a decision is already stored for the
 * session (reuse it); the organization turned on the bot challenge service (otherwise today's rule applies).
 */
public class BotDetectionService {

    private static final Log log = LogFactory.getLog(BotDetectionService.class);
    private static final BotDetectionService INSTANCE = new BotDetectionService();

    /** Context property holding the stored decision (an {@link BotDetectionDecision.Action} name). */
    public static final String DECISION_PROPERTY = "botDetection.decision";
    /** Context property holding the service's reference for the stored decision, sent back on verification. */
    public static final String REFERENCE_PROPERTY = "botDetection.reference";

    private static final String USER_AGENT_HEADER = "User-Agent";
    private static final String SSO_LOGIN_ENABLE_ALWAYS = CaptchaConstants.SSO_LOGIN_RECAPTCHA_CONNECTOR_NAME +
            CaptchaConstants.ReCaptchaConnectorPropertySuffixes.ENABLE_ALWAYS;
    private static final String SSO_LOGIN_ENABLE = CaptchaConstants.SSO_LOGIN_RECAPTCHA_CONNECTOR_NAME +
            CaptchaConstants.ReCaptchaConnectorPropertySuffixes.ENABLE;
    private static final String[] CONNECTOR_PROPERTIES = new BotChallengeServiceConnector().getPropertyNames();

    private BotDetectionService() {

    }

    public static BotDetectionService getInstance() {

        return INSTANCE;
    }

    /**
     * @return True if the server allows bot detection. Each organization still has to turn its service on.
     */
    public boolean isEnabled() {

        return getConfig().isEnabled();
    }

    public BotDetectionConfig getConfig() {

        return CaptchaDataHolder.getInstance().getBotDetectionConfig();
    }

    /**
     * Resolve an organization's Bot Challenge Service settings.
     *
     * @param tenantDomain Tenant domain.
     * @return Settings, or null when the server or the organization hasn't turned the service on.
     * @throws BotDetectionException If the service is on but can't be used as configured.
     */
    public BotChallengeServiceSettings getSettings(String tenantDomain) throws BotDetectionException {

        BotDetectionConfig config = getConfig();
        if (!config.isEnabled() || StringUtils.isBlank(tenantDomain)) {
            return null;
        }
        IdentityGovernanceService governanceService = CaptchaDataHolder.getInstance().getIdentityGovernanceService();
        if (governanceService == null) {
            return null;
        }
        Map<String, String> values = new HashMap<>();
        try {
            Property[] properties = governanceService.getConfiguration(CONNECTOR_PROPERTIES, tenantDomain);
            if (properties != null) {
                for (Property property : properties) {
                    if (property != null && property.getName() != null) {
                        values.put(property.getName(), property.getValue());
                    }
                }
            }
        } catch (IdentityGovernanceException | IdentityRuntimeException e) {
            throw new BotDetectionException("Unable to load the Bot Challenge Service settings of " + tenantDomain, e);
        }
        return BotChallengeServiceSettings.resolve(values, config);
    }

    /**
     * Ask the organization's bot challenge service for a decision.
     *
     * @param request Request details, with the tenant set.
     * @return The decision, the failure policy's decision if the service fails, or null when the service isn't on
     * for the organization, in which case callers keep today's rule.
     */
    public BotDetectionDecision getDecision(BotDetectionRequest request) {

        BotChallengeServiceSettings settings;
        try {
            settings = getSettings(request.getTenantDomain());
        } catch (BotDetectionException e) {
            log.warn(e.getMessage() + ". Showing the captcha for " + request);
            return BotDetectionDecision.of(BotDetectionDecision.Action.CAPTCHA);
        }
        if (settings == null) {
            return null;
        }
        try {
            BotDetectionDecision decision = BotChallengeServiceClient.getInstance()
                    .decide(settings, request, getConfig().getRetryCount());
            if (log.isDebugEnabled()) {
                log.debug("Bot challenge decision " + decision + " for " + request);
            }
            return decision;
        } catch (BotDetectionException | RuntimeException e) {
            BotDetectionDecision.Action fallback = settings.isAllowOnError() ? BotDetectionDecision.Action.ALLOW :
                    BotDetectionDecision.Action.CAPTCHA;
            log.warn("Bot challenge service decision failed: " + e.getMessage() + ". Applying " + fallback +
                    " for " + request);
            if (log.isDebugEnabled()) {
                log.debug("Bot challenge service decision failure.", e);
            }
            return BotDetectionDecision.of(fallback);
        }
    }

    /**
     * Decision for a login session, in this order: the organization must protect login with reCAPTCHA; an
     * application script that called skipLoginCaptcha gets ALLOW; a stored decision is reused; otherwise the
     * organization's bot challenge service is asked once and its answer stored in the authentication context.
     *
     * @param request        Current HTTP request.
     * @param sessionDataKey sessionDataKey of the login session.
     * @param username       Username, if known.
     * @return The action, or null when nothing here applies and callers keep today's rule: the session is
     * unknown, the organization doesn't protect login, or its bot challenge service isn't on.
     */
    public BotDetectionDecision.Action getLoginAction(HttpServletRequest request, String sessionDataKey,
                                                      String username) {

        if (StringUtils.isBlank(sessionDataKey)) {
            return null;
        }
        AuthenticationContext context = FrameworkUtils.getAuthenticationContextFromCache(sessionDataKey);
        if (context == null || !isLoginProtected(getTenant(context))) {
            return null;
        }
        if (CaptchaUtil.isLoginCaptchaSkipped(context)) {
            return BotDetectionDecision.Action.ALLOW;
        }
        if (!isEnabled()) {
            return null;
        }

        Object stored = context.getProperty(DECISION_PROPERTY);
        if (stored != null) {
            return BotDetectionDecision.Action.fromValue(stored.toString());
        }

        BotDetectionDecision decision = getDecision(buildRequest(request, BotDetectionRequest.FLOW_TYPE_LOGIN,
                sessionDataKey, getTenant(context), context.getServiceProviderName(), username)
                .setApplicationId(context.getServiceProviderResourceId()));
        if (decision == null) {
            return null;
        }
        context.setProperty(DECISION_PROPERTY, decision.getAction().name());
        if (decision.getReference() != null) {
            context.setProperty(REFERENCE_PROPERTY, decision.getReference());
        }
        FrameworkUtils.addAuthenticationContextToCache(sessionDataKey, context);
        if (log.isDebugEnabled()) {
            log.debug("Stored bot challenge decision " + decision + " for login session " + sessionDataKey);
        }
        return decision.getAction();
    }

    /**
     * Have the organization's bot challenge service verify a captcha token.
     *
     * @param request Request details, with the tenant and token set, and the decision's reference if there was one.
     * @return TRUE if the service accepted the token, FALSE if it rejected it (or failed, unless the organization
     * allows submits on verification failures), or null when the service isn't on for the organization, in which
     * case IS checks the token with Google as before.
     */
    public Boolean verify(BotDetectionRequest request) {

        BotChallengeServiceSettings settings;
        try {
            settings = getSettings(request.getTenantDomain());
        } catch (BotDetectionException e) {
            log.warn(e.getMessage() + ". Rejecting the captcha token for " + request);
            return Boolean.FALSE;
        }
        if (settings == null) {
            return null;
        }
        try {
            boolean valid = BotChallengeServiceClient.getInstance()
                    .verify(settings, request, getConfig().getRetryCount());
            if (log.isDebugEnabled()) {
                log.debug("Captcha token " + (valid ? "accepted" : "rejected") + " by the bot challenge service for " +
                        request);
            }
            return valid;
        } catch (BotDetectionException | RuntimeException e) {
            log.warn("Bot challenge service verification failed: " + e.getMessage() + ". " +
                    (settings.isAllowOnVerifyError() ? "Accepting" : "Rejecting") + " the submit for " + request);
            if (log.isDebugEnabled()) {
                log.debug("Bot challenge service verification failure.", e);
            }
            return settings.isAllowOnVerifyError();
        }
    }

    /**
     * Verify a captcha token for a caller that has no decision to refer to, such as recovery or self sign-up. The
     * tenant and client details come from the thread's context.
     *
     * @param token Captcha token.
     * @return As {@link #verify(BotDetectionRequest)}.
     */
    public Boolean validateToken(String token) {

        if (!isEnabled()) {
            return null;
        }
        String tenantDomain = IdentityTenantUtil.getTenantDomainFromContext();
        return verify(buildRequestFromIdentityContext(null, null, tenantDomain, null).setCaptchaToken(token));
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
        String tenant = context == null ? IdentityTenantUtil.getTenantDomainFromContext() : getTenant(context);
        Object reference = context == null ? null : context.getProperty(REFERENCE_PROPERTY);
        BotDetectionRequest botDetectionRequest = buildRequest(request, BotDetectionRequest.FLOW_TYPE_LOGIN,
                sessionDataKey, tenant, context == null ? null : context.getServiceProviderName(), username)
                .setApplicationId(context == null ? null : context.getServiceProviderResourceId())
                .setCaptchaToken(token)
                .setReference(reference == null ? null : reference.toString());
        return verify(botDetectionRequest);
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
     * @param username     Username, if known. Sent only when the organization allows it.
     * @return Bot detection request.
     */
    public BotDetectionRequest buildRequest(HttpServletRequest httpRequest, String flowType, String sessionId,
                                            String tenantDomain, String application, String username) {

        return new BotDetectionRequest()
                .setFlowType(flowType)
                .setSessionId(sessionId)
                .setTenantDomain(tenantDomain)
                .setApplication(application)
                .setClientIp(IdentityUtil.getClientIpAddress(httpRequest))
                .setUserAgent(httpRequest.getHeader(USER_AGENT_HEADER))
                .setCorrelationId(httpRequest.getHeader(getConfig().getCorrelationHeader()))
                .setRequestPath(httpRequest.getRequestURI())
                .setUsername(StringUtils.trimToNull(username))
                .setHeaders(getHeaders(httpRequest));
    }

    /**
     * Build a request from the thread's identity context, used by flow listeners, which don't get the HTTP request,
     * and by token checks that have no login session.
     *
     * @param flowType      Flow type.
     * @param flowId        Flow ID.
     * @param tenantDomain  Tenant domain.
     * @param applicationId Application ID, if known.
     * @return Bot detection request.
     */
    public BotDetectionRequest buildRequestFromIdentityContext(String flowType, String flowId, String tenantDomain,
                                                               String applicationId) {

        BotDetectionRequest botDetectionRequest = new BotDetectionRequest()
                .setFlowType(flowType)
                .setSessionId(flowId)
                .setTenantDomain(tenantDomain)
                .setApplicationId(applicationId);

        IdentityContext identityContext = IdentityContext.getThreadLocalIdentityContext();
        Request request = identityContext == null ? null : identityContext.getRequest();
        if (request == null) {
            if (log.isDebugEnabled()) {
                log.debug("No request in the identity context for flow " + flowId +
                        ". Sending the bot challenge request without client details.");
            }
            return botDetectionRequest;
        }
        Map<String, List<String>> headers = new HashMap<>();
        if (request.getHeaders() != null) {
            for (Header header : request.getHeaders()) {
                if (header != null && header.getName() != null) {
                    headers.put(header.getName().toLowerCase(Locale.ROOT), header.getValue());
                }
            }
        }
        return botDetectionRequest
                .setClientIp(request.getIpAddress())
                .setUserAgent(first(headers, USER_AGENT_HEADER))
                .setCorrelationId(first(headers, getConfig().getCorrelationHeader()))
                .setHeaders(headers);
    }

    /**
     * @return Page shown instead of a blocked login.
     */
    public String getAccessDeniedPage() {

        return CaptchaUtil.getErrorPage("Access denied",
                "Your request could not be processed. Please contact your administrator.");
    }

    private static Map<String, List<String>> getHeaders(HttpServletRequest request) {

        Enumeration<String> names = request.getHeaderNames();
        if (names == null) {
            return Collections.emptyMap();
        }
        Map<String, List<String>> headers = new HashMap<>();
        while (names.hasMoreElements()) {
            String name = names.nextElement();
            Enumeration<String> values = request.getHeaders(name);
            headers.put(name.toLowerCase(Locale.ROOT), values == null ? Collections.emptyList() :
                    Collections.list(values));
        }
        return headers;
    }

    private static String first(Map<String, List<String>> headers, String name) {

        if (StringUtils.isBlank(name)) {
            return null;
        }
        List<String> values = headers.get(name.toLowerCase(Locale.ROOT));
        return values == null || values.isEmpty() ? null : values.get(0);
    }
}
