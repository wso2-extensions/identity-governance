/*
 * Copyright (c) 2016-2026, WSO2 LLC. (http://www.wso2.com).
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

package org.wso2.carbon.identity.captcha.filter;

import edu.umd.cs.findbugs.annotations.SuppressFBWarnings;
import org.apache.commons.lang.StringUtils;
import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;
import org.wso2.carbon.identity.application.authentication.framework.context.AuthenticationContext;
import org.wso2.carbon.identity.application.authentication.framework.util.FrameworkUtils;
import org.wso2.carbon.identity.captcha.connector.CaptchaConnector;
import org.wso2.carbon.identity.captcha.connector.CaptchaPostValidationResponse;
import org.wso2.carbon.identity.captcha.connector.CaptchaPreValidationResponse;
import org.wso2.carbon.identity.captcha.exception.CaptchaClientException;
import org.wso2.carbon.identity.captcha.exception.CaptchaException;
import org.wso2.carbon.identity.captcha.internal.CaptchaDataHolder;
import org.wso2.carbon.identity.captcha.util.CaptchaConstants;
import org.wso2.carbon.identity.captcha.util.CaptchaHttpServletRequestWrapper;
import org.wso2.carbon.identity.captcha.util.CaptchaHttpServletResponseWrapper;
import org.wso2.carbon.identity.captcha.util.CaptchaUtil;
import org.wso2.carbon.identity.core.util.IdentityUtil;

import java.io.IOException;
import java.util.List;
import java.util.Map;
import javax.servlet.Filter;
import javax.servlet.FilterChain;
import javax.servlet.FilterConfig;
import javax.servlet.ServletException;
import javax.servlet.ServletRequest;
import javax.servlet.ServletResponse;
import javax.servlet.http.HttpServletRequest;
import javax.servlet.http.HttpServletResponse;

/**
 * Captcha filter.
 */
public class CaptchaFilter implements Filter {

    private static final Log log = LogFactory.getLog(CaptchaFilter.class);
    private static final String COMMON_AUTH_REQUEST_URI = "/commonauth";

    @Override
    public void init(FilterConfig filterConfig) throws ServletException {

        if (log.isDebugEnabled()) {
            log.debug("Captcha filter activated.");
        }
    }

    @Override
    @SuppressFBWarnings("UNVALIDATED_REDIRECT")
    public void doFilter(ServletRequest servletRequest, ServletResponse servletResponse, FilterChain filterChain)
            throws IOException, ServletException {

        try {

            if (!CaptchaDataHolder.getInstance().isReCaptchaEnabled() ||
                    isCaptchaDisabledForConsoleLogin(servletRequest) || isLoginCaptchaSkipped(servletRequest)) {
                filterChain.doFilter(servletRequest, servletResponse);
                return;
            }

            // Wrap Servlet request for password recovery flow as the data are in POST body of request.
            // May need multiple reads of request body value from connectors.
            if (servletRequest instanceof HttpServletRequest) {
                String currentPath = ((HttpServletRequest) servletRequest).getRequestURI();

                if (StringUtils.isNotBlank(currentPath) &&
                        CaptchaUtil.isPathAvailable(currentPath, CaptchaDataHolder.getInstance()
                                .getReCaptchaRequestWrapUrls())) {
                    servletRequest = new CaptchaHttpServletRequestWrapper((HttpServletRequest) servletRequest);
                }
            }

            List<CaptchaConnector> captchaConnectors = CaptchaDataHolder.getInstance().getCaptchaConnectors();

            CaptchaConnector selectedCaptchaConnector = null;
            for (CaptchaConnector captchaConnector : captchaConnectors) {
                if (captchaConnector.canHandle(servletRequest, servletResponse) && (selectedCaptchaConnector == null ||
                        captchaConnector.getPriority() > selectedCaptchaConnector.getPriority())) {
                    selectedCaptchaConnector = captchaConnector;
                }
            }

            if (selectedCaptchaConnector == null) {
                filterChain.doFilter(servletRequest, servletResponse);
                return;
            }

            // Check whether captcha is required or will reach to the max failed attempts with the current attempt.
            CaptchaPreValidationResponse captchaPreValidationResponse = selectedCaptchaConnector
                    .preValidate(servletRequest, servletResponse);

            if (captchaPreValidationResponse == null) {
                // Captcha connector failed to response. Default is success.
                filterChain.doFilter(servletRequest, servletResponse);
                return;
            }

            HttpServletRequest httpRequest = (HttpServletRequest) servletRequest;
            HttpServletResponse httpResponse = (HttpServletResponse) servletResponse;

            // Blocked by bot detection: don't process the request.
            if (StringUtils.isNotBlank(captchaPreValidationResponse.getBlockRedirectUrl())) {
                log.warn("Request to " + httpRequest.getRequestURI() + " was blocked by bot detection.");
                httpResponse.sendRedirect(captchaPreValidationResponse.getBlockRedirectUrl());
                return;
            }

            if (captchaPreValidationResponse.isCaptchaValidationRequired()) {
                String redirectURL;
                boolean isAuthenticationFlow;

                AuthenticationContext authenticationContext = FrameworkUtils.getContextData(httpRequest);
                // Fallback option to use referer url in case of password/username recovery and self registration
                if (authenticationContext != null) {
                    isAuthenticationFlow = true;
                    redirectURL = authenticationContext.getRedirectURL();
                } else {
                    isAuthenticationFlow = false;
                    redirectURL = httpRequest.getHeader("referer");
                }

                try {
                    boolean validCaptcha = selectedCaptchaConnector.verifyCaptcha(servletRequest, servletResponse);
                    if (!validCaptcha) {
                        log.warn("Captcha validation failed for the user.");
                        httpResponse.sendRedirect(CaptchaUtil.getOnFailRedirectUrl(redirectURL,
                                captchaPreValidationResponse.getOnCaptchaFailRedirectUrls(),
                                captchaPreValidationResponse.getCaptchaAttributes(), isAuthenticationFlow));
                        return;
                    }
                } catch (CaptchaClientException e) {
                    log.warn("Captcha validation failed for the user. Cause : " + e.getMessage());
                    httpResponse.sendRedirect(CaptchaUtil.getOnFailRedirectUrl(redirectURL,
                            captchaPreValidationResponse.getOnCaptchaFailRedirectUrls(),
                            captchaPreValidationResponse.getCaptchaAttributes(), isAuthenticationFlow));
                    return;
                }
            }

            // Enable reCaptcha for the destination.
            if (captchaPreValidationResponse.isEnableCaptchaForRequestPath()) {
                if (captchaPreValidationResponse.getCaptchaAttributes() != null) {
                    for (Map.Entry<String, String> parameter : captchaPreValidationResponse.getCaptchaAttributes()
                            .entrySet()) {
                        servletRequest.setAttribute(parameter.getKey(), parameter.getValue());
                    }
                }
                doFilter(captchaPreValidationResponse, servletRequest, servletResponse, filterChain);
                return;
            }

            // Below the no. of max failed attempts, including the current attempt
            if (!captchaPreValidationResponse.isPostValidationRequired() || (!captchaPreValidationResponse
                    .isCaptchaValidationRequired() && !captchaPreValidationResponse.isMaxFailedLimitReached())) {
                doFilter(captchaPreValidationResponse, servletRequest, servletResponse, filterChain);
                return;
            }

            CaptchaHttpServletResponseWrapper responseWrapper = new CaptchaHttpServletResponseWrapper(httpResponse);
            doFilter(captchaPreValidationResponse, servletRequest, responseWrapper, filterChain);

            CaptchaPostValidationResponse postValidationResponse = selectedCaptchaConnector
                    .postValidate(servletRequest, responseWrapper);

            // The connector replaced the redirect, for example to add or remove reCaptcha=true.
            if (postValidationResponse != null && StringUtils.isNotBlank(postValidationResponse.getRedirectUrl())
                    && responseWrapper.isRedirect()) {
                httpResponse.sendRedirect(postValidationResponse.getRedirectUrl());
                return;
            }

            // Check whether this attempt is failed
            if (postValidationResponse == null || postValidationResponse.isSuccessfulAttempt()) {
                if (responseWrapper.isRedirect()) {
                    httpResponse.sendRedirect(responseWrapper.getRedirectURL());
                }
                return;
            }

            if (postValidationResponse.isEnableCaptchaResponsePath() && responseWrapper.isRedirect()) {
                httpResponse.sendRedirect(CaptchaUtil.getUpdatedUrl(responseWrapper.getRedirectURL(),
                        postValidationResponse.getCaptchaAttributes()));
            }
        } catch (CaptchaException e) {
            log.error("Error occurred in processing captcha.", e);
            ((HttpServletResponse) servletResponse).sendRedirect(CaptchaUtil.getErrorPage("Server Error", "Something " +
                    "went wrong. Please try again"));
        }
    }

    @Override
    public void destroy() {

    }

    private void doFilter(CaptchaPreValidationResponse preValidationResponse, ServletRequest servletRequest,
                          ServletResponse servletResponse, FilterChain filterChain)
            throws IOException, ServletException {
        if (preValidationResponse.getWrappedHttpServletRequest() != null) {
            filterChain.doFilter(preValidationResponse.getWrappedHttpServletRequest(), servletResponse);
        } else {
            filterChain.doFilter(servletRequest, servletResponse);
        }
    }

    private boolean isLoginCaptchaSkipped(ServletRequest servletRequest) {

        if (!(servletRequest instanceof HttpServletRequest) ||
                !COMMON_AUTH_REQUEST_URI.equals(((HttpServletRequest) servletRequest).getRequestURI())) {
            return false;
        }
        boolean skipped = CaptchaUtil.isLoginCaptchaSkipped(
                servletRequest.getParameter(FrameworkUtils.SESSION_DATA_KEY));
        if (skipped && log.isDebugEnabled()) {
            log.debug("Skipping captcha validation: the application's adaptive script turned it off for this login.");
        }
        return skipped;
    }

    private boolean isCaptchaDisabledForConsoleLogin(ServletRequest servletRequest) {

        if (!Boolean.parseBoolean(IdentityUtil.getProperty(CaptchaConstants.DISABLE_CAPTCHA_FOR_CONSOLE_LOGIN))) {
            if (log.isDebugEnabled()) {
                log.debug(CaptchaConstants.DISABLE_CAPTCHA_FOR_CONSOLE_LOGIN + " property is not enabled.");
            }
            return false;
        }

        if (!(servletRequest instanceof HttpServletRequest)) {
            return false;
        }

        HttpServletRequest httpRequest = (HttpServletRequest) servletRequest;
        if (!COMMON_AUTH_REQUEST_URI.equals(httpRequest.getRequestURI())) {
            if (log.isDebugEnabled()) {
                log.debug("Request URI: " + httpRequest.getRequestURI() + " is not a login request");
            }
            return false;
        }

        String sessionDataKey = servletRequest.getParameter(FrameworkUtils.SESSION_DATA_KEY);
        if (sessionDataKey == null) {
            return false;
        }
        AuthenticationContext context = FrameworkUtils.getAuthenticationContextFromCache(sessionDataKey);
        if (context == null) {
            if (log.isDebugEnabled()) {
                log.debug("Authentication context is not found in the cache for session data key: " + sessionDataKey);
            }
            return false;
        }

        if (context.getServiceProviderName() != null &&
                context.getServiceProviderName().equals(CaptchaConstants.CONSOLE_APPLICATION_NAME)) {
            if (log.isDebugEnabled()) {
                log.debug("Skipping captcha validation for Console application login.");
            }
            return true;
        }

        return false;
    }
}
