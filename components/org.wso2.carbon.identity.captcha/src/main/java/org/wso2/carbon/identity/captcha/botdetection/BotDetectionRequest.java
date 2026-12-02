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

import java.util.Collections;
import java.util.List;
import java.util.Map;

/**
 * Details of a request that IS is about to answer with a protected page, or of a captcha submit, as sent to the
 * bot challenge service.
 */
public class BotDetectionRequest {

    /** Login flow type. Flow-based flows use the flow engine's type, such as REGISTRATION. */
    public static final String FLOW_TYPE_LOGIN = "LOGIN";

    private String flowType;
    private String sessionId;
    private String tenantDomain;
    private String application;
    private String applicationId;
    private String clientIp;
    private String userAgent;
    private String correlationId;
    private String requestPath;
    private String username;
    private String captchaToken;
    private String reference;
    private Map<String, List<String>> headers = Collections.emptyMap();

    /**
     * @return LOGIN, or the flow engine's flow type (REGISTRATION, PASSWORD_RECOVERY, ...).
     */
    public String getFlowType() {

        return flowType;
    }

    public BotDetectionRequest setFlowType(String flowType) {

        this.flowType = flowType;
        return this;
    }

    /**
     * @return The sessionDataKey for login, or the flow ID for flows. Links later calls to the same session.
     */
    public String getSessionId() {

        return sessionId;
    }

    public BotDetectionRequest setSessionId(String sessionId) {

        this.sessionId = sessionId;
        return this;
    }

    public String getTenantDomain() {

        return tenantDomain;
    }

    public BotDetectionRequest setTenantDomain(String tenantDomain) {

        this.tenantDomain = tenantDomain;
        return this;
    }

    /**
     * @return Application name, when known.
     */
    public String getApplication() {

        return application;
    }

    public BotDetectionRequest setApplication(String application) {

        this.application = application;
        return this;
    }

    /**
     * @return Application resource ID, when known.
     */
    public String getApplicationId() {

        return applicationId;
    }

    public BotDetectionRequest setApplicationId(String applicationId) {

        this.applicationId = applicationId;
        return this;
    }

    /**
     * @return Request headers by lower-case name. Only the ones the organization allows are forwarded.
     */
    public Map<String, List<String>> getHeaders() {

        return headers;
    }

    public BotDetectionRequest setHeaders(Map<String, List<String>> headers) {

        this.headers = headers == null ? Collections.emptyMap() : headers;
        return this;
    }

    public String getClientIp() {

        return clientIp;
    }

    public BotDetectionRequest setClientIp(String clientIp) {

        this.clientIp = clientIp;
        return this;
    }

    public String getUserAgent() {

        return userAgent;
    }

    public BotDetectionRequest setUserAgent(String userAgent) {

        this.userAgent = userAgent;
        return this;
    }

    /**
     * @return Value of the configured correlation header on the current request, if present.
     */
    public String getCorrelationId() {

        return correlationId;
    }

    public BotDetectionRequest setCorrelationId(String correlationId) {

        this.correlationId = correlationId;
        return this;
    }

    public String getRequestPath() {

        return requestPath;
    }

    public BotDetectionRequest setRequestPath(String requestPath) {

        this.requestPath = requestPath;
        return this;
    }

    /**
     * @return Username, only when it is already known and {@code send_username} is enabled.
     */
    public String getUsername() {

        return username;
    }

    public BotDetectionRequest setUsername(String username) {

        this.username = username;
        return this;
    }

    /**
     * @return The captcha token the user submitted. Set only for a verification.
     */
    public String getCaptchaToken() {

        return captchaToken;
    }

    public BotDetectionRequest setCaptchaToken(String captchaToken) {

        this.captchaToken = captchaToken;
        return this;
    }

    /**
     * @return The provider's reference from the decision for this session or flow, if it returned one.
     */
    public String getReference() {

        return reference;
    }

    public BotDetectionRequest setReference(String reference) {

        this.reference = reference;
        return this;
    }

    @Override
    public String toString() {

        return "flowType=" + flowType + ", sessionId=" + sessionId + ", tenant=" + tenantDomain +
                ", correlationId=" + correlationId;
    }
}
