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

import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParseException;
import com.google.gson.JsonParser;
import org.apache.commons.lang.StringUtils;
import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;
import org.apache.hc.client5.http.classic.methods.HttpPost;
import org.apache.hc.client5.http.config.RequestConfig;
import org.apache.hc.client5.http.impl.classic.CloseableHttpClient;
import org.apache.hc.core5.http.ContentType;
import org.apache.hc.core5.http.HttpEntity;
import org.apache.hc.core5.http.HttpHeaders;
import org.apache.hc.core5.http.io.entity.StringEntity;
import org.apache.hc.core5.util.Timeout;
import org.wso2.carbon.identity.core.util.IdentityTenantUtil;
import org.wso2.carbon.utils.httpclient5.HTTPClientUtils;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.Base64;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.UUID;
import java.util.function.Supplier;

/**
 * Calls an organization's bot challenge service. One endpoint takes two events, in the style of an Actions
 * extension:
 * <pre>
 * POST {endpoint}
 * {"requestId": "...", "eventType": "CHALLENGE_DECISION" | "CHALLENGE_VERIFICATION",
 *  "event": {"tenant": {...}, "application": {...}, "user": {...}, "flow": {"type": "LOGIN", "id": "..."},
 *            "request": {"clientIp": "...", "userAgent": "...", "path": "...", "additionalHeaders": [...]},
 *            "captcha": {"token": "...", "reference": "..."}}}       (captcha only on verification)
 *
 * {"actionStatus": "SUCCESS", "data": {"decision": "ALLOW" | "CAPTCHA", "reference": "..."}}
 * {"actionStatus": "FAILED", "failureReason": "...", "failureDescription": "..."}   block, or reject the token
 * {"actionStatus": "ERROR", "errorMessage": "...", "errorDescription": "..."}       the failure policy applies
 * </pre>
 * The service checks the captcha token with the captcha provider using its own secret, so IS doesn't call Google.
 */
public class BotChallengeServiceClient {

    public static final String EVENT_DECISION = "CHALLENGE_DECISION";
    public static final String EVENT_VERIFICATION = "CHALLENGE_VERIFICATION";

    static final String STATUS_SUCCESS = "SUCCESS";
    static final String STATUS_FAILED = "FAILED";
    static final String STATUS_ERROR = "ERROR";
    /** Largest response body read from the service. Anything larger is treated as a failed call. */
    static final int MAX_RESPONSE_BYTES = 64 * 1024;

    private static final Log log = LogFactory.getLog(BotChallengeServiceClient.class);
    private static final BotChallengeServiceClient INSTANCE = new BotChallengeServiceClient();

    private final Supplier<CloseableHttpClient> httpClientFactory;
    private volatile CloseableHttpClient httpClient;

    private BotChallengeServiceClient() {

        this(() -> HTTPClientUtils.createClientWithCustomHostnameVerifier().build());
    }

    /**
     * @param httpClientFactory Creates the HTTP client on first use.
     */
    BotChallengeServiceClient(Supplier<CloseableHttpClient> httpClientFactory) {

        this.httpClientFactory = httpClientFactory;
    }

    public static BotChallengeServiceClient getInstance() {

        return INSTANCE;
    }

    /**
     * Ask for a decision before a protected page.
     *
     * @param settings   The organization's settings.
     * @param request    Request details.
     * @param retryCount Retries after a connection failure or an HTTP 5xx.
     * @return ALLOW or CAPTCHA with the service's reference, or BLOCK when the service answered FAILED.
     * @throws BotDetectionException If no usable answer was received, including an ERROR answer.
     */
    public BotDetectionDecision decide(BotChallengeServiceSettings settings, BotDetectionRequest request,
                                       int retryCount) throws BotDetectionException {

        JsonObject response = call(settings, toJson(EVENT_DECISION, request, settings), retryCount);
        return parseDecision(response);
    }

    /**
     * Ask the service to verify a captcha token.
     *
     * @param settings   The organization's settings.
     * @param request    Request details, with the token and, when there was a decision, its reference.
     * @param retryCount Retries after a connection failure or an HTTP 5xx.
     * @return True if the service accepted the token, false if it answered FAILED.
     * @throws BotDetectionException If no usable answer was received, including an ERROR answer.
     */
    public boolean verify(BotChallengeServiceSettings settings, BotDetectionRequest request, int retryCount)
            throws BotDetectionException {

        JsonObject response = call(settings, toJson(EVENT_VERIFICATION, request, settings), retryCount);
        return parseVerification(response);
    }

    private JsonObject call(BotChallengeServiceSettings settings, JsonObject payload, int retryCount)
            throws BotDetectionException {

        BotDetectionException last = null;
        for (int attempt = 0; attempt <= retryCount; attempt++) {
            try {
                return post(settings, payload);
            } catch (RetryableException e) {
                last = new BotDetectionException(e.getMessage(), e);
                if (log.isDebugEnabled() && attempt < retryCount) {
                    log.debug("Retrying the bot challenge service call after: " + e.getMessage());
                }
            }
        }
        throw last;
    }

    private JsonObject post(BotChallengeServiceSettings settings, JsonObject payload)
            throws BotDetectionException, RetryableException {

        Timeout timeout = Timeout.ofMilliseconds(settings.getTimeoutMs());
        HttpPost httpPost = new HttpPost(settings.getEndpoint());
        httpPost.setConfig(RequestConfig.custom()
                .setConnectionRequestTimeout(timeout)
                .setConnectTimeout(timeout)
                .setResponseTimeout(timeout)
                .build());
        httpPost.setHeader(HttpHeaders.ACCEPT, ContentType.APPLICATION_JSON.getMimeType());
        addAuthentication(httpPost, settings);
        httpPost.setEntity(new StringEntity(payload.toString(), ContentType.APPLICATION_JSON));

        Object result;
        try {
            result = getHttpClient().execute(httpPost, response -> {
                int status = response.getCode();
                String body;
                try {
                    body = readBounded(response.getEntity(), MAX_RESPONSE_BYTES);
                } catch (IOException e) {
                    return new BotDetectionException(e.getMessage(), e);
                }
                if (status >= 500) {
                    return new RetryableException("Bot challenge service returned HTTP " + status);
                }
                JsonObject json;
                try {
                    json = parseObject(body);
                } catch (BotDetectionException e) {
                    return e;
                }
                // Like Actions, SUCCESS and FAILED come with 200; an ERROR answer may come with a 4xx.
                if (status != 200 && !STATUS_ERROR.equals(getString(json, "actionStatus"))) {
                    return new BotDetectionException("Bot challenge service returned HTTP " + status);
                }
                return json;
            });
        } catch (IOException e) {
            throw new RetryableException("Bot challenge service call failed: " + e.getMessage(), e);
        }
        if (result instanceof RetryableException) {
            throw (RetryableException) result;
        }
        if (result instanceof BotDetectionException) {
            throw (BotDetectionException) result;
        }
        return (JsonObject) result;
    }

    static void addAuthentication(HttpPost httpPost, BotChallengeServiceSettings settings) {

        switch (settings.getAuthType()) {
            case BASIC:
                String credentials = settings.getAuthUsername() + ":" + settings.getAuthSecret();
                httpPost.setHeader(HttpHeaders.AUTHORIZATION, "Basic " +
                        Base64.getEncoder().encodeToString(credentials.getBytes(StandardCharsets.UTF_8)));
                break;
            case BEARER:
                httpPost.setHeader(HttpHeaders.AUTHORIZATION, "Bearer " + settings.getAuthSecret());
                break;
            case API_KEY:
                httpPost.setHeader(settings.getAuthUsername(), settings.getAuthSecret());
                break;
            default:
                break;
        }
    }

    /**
     * Build the event sent to the service.
     */
    static JsonObject toJson(String eventType, BotDetectionRequest request, BotChallengeServiceSettings settings) {

        JsonObject event = new JsonObject();
        if (StringUtils.isNotBlank(request.getTenantDomain())) {
            JsonObject tenant = new JsonObject();
            tenant.addProperty("id", tenantId(request.getTenantDomain()));
            tenant.addProperty("name", request.getTenantDomain());
            event.add("tenant", tenant);
        }
        if (request.getApplicationId() != null || request.getApplication() != null) {
            JsonObject application = new JsonObject();
            addIfPresent(application, "id", request.getApplicationId());
            addIfPresent(application, "name", request.getApplication());
            event.add("application", application);
        }
        if (settings.isSendUsername() && StringUtils.isNotBlank(request.getUsername())) {
            JsonObject user = new JsonObject();
            user.addProperty("username", request.getUsername());
            event.add("user", user);
        }
        if (request.getFlowType() != null || request.getSessionId() != null) {
            JsonObject flow = new JsonObject();
            addIfPresent(flow, "type", request.getFlowType());
            addIfPresent(flow, "id", request.getSessionId());
            event.add("flow", flow);
        }

        JsonObject httpRequest = new JsonObject();
        addIfPresent(httpRequest, "clientIp", request.getClientIp());
        addIfPresent(httpRequest, "userAgent", request.getUserAgent());
        addIfPresent(httpRequest, "path", request.getRequestPath());
        JsonArray headers = new JsonArray();
        for (Map.Entry<String, List<String>> header : request.getHeaders().entrySet()) {
            if (header.getKey() == null || !settings.getAllowedHeaders().contains(
                    header.getKey().toLowerCase(Locale.ROOT))) {
                continue;
            }
            JsonObject entry = new JsonObject();
            entry.addProperty("name", header.getKey().toLowerCase(Locale.ROOT));
            JsonArray values = new JsonArray();
            if (header.getValue() != null) {
                header.getValue().forEach(values::add);
            }
            entry.add("value", values);
            headers.add(entry);
        }
        httpRequest.add("additionalHeaders", headers);
        event.add("request", httpRequest);

        if (EVENT_VERIFICATION.equals(eventType)) {
            JsonObject captcha = new JsonObject();
            addIfPresent(captcha, "token", request.getCaptchaToken());
            addIfPresent(captcha, "reference", request.getReference());
            event.add("captcha", captcha);
        }

        JsonObject json = new JsonObject();
        json.addProperty("requestId", StringUtils.isNotBlank(request.getCorrelationId()) ?
                request.getCorrelationId() : UUID.randomUUID().toString());
        json.addProperty("eventType", eventType);
        json.add("event", event);
        return json;
    }

    /**
     * SUCCESS gives data.decision (ALLOW or CAPTCHA; anything else counts as CAPTCHA), FAILED means block, and
     * ERROR or anything else is a failure.
     */
    static BotDetectionDecision parseDecision(JsonObject response) throws BotDetectionException {

        String status = getString(response, "actionStatus");
        if (STATUS_SUCCESS.equals(status)) {
            JsonElement data = response.get("data");
            JsonObject dataObject = data != null && data.isJsonObject() ? data.getAsJsonObject() : new JsonObject();
            String decision = getString(dataObject, "decision");
            BotDetectionDecision.Action action = "ALLOW".equalsIgnoreCase(StringUtils.trim(decision)) ?
                    BotDetectionDecision.Action.ALLOW : BotDetectionDecision.Action.CAPTCHA;
            if (action == BotDetectionDecision.Action.CAPTCHA && !"CAPTCHA".equalsIgnoreCase(
                    StringUtils.trim(decision)) && log.isDebugEnabled()) {
                log.debug("Bot challenge service decision '" + decision + "'; treating it as CAPTCHA.");
            }
            return new BotDetectionDecision(action, getString(dataObject, "reference"));
        }
        if (STATUS_FAILED.equals(status)) {
            if (log.isDebugEnabled()) {
                log.debug("Bot challenge service blocked the request: " + getString(response, "failureReason"));
            }
            return BotDetectionDecision.of(BotDetectionDecision.Action.BLOCK);
        }
        throw failure(response, status);
    }

    /**
     * SUCCESS accepts the token, FAILED rejects it, and ERROR or anything else is a failure.
     */
    static boolean parseVerification(JsonObject response) throws BotDetectionException {

        String status = getString(response, "actionStatus");
        if (STATUS_SUCCESS.equals(status)) {
            return true;
        }
        if (STATUS_FAILED.equals(status)) {
            if (log.isDebugEnabled()) {
                log.debug("Bot challenge service rejected the captcha token: " +
                        getString(response, "failureReason"));
            }
            return false;
        }
        throw failure(response, status);
    }

    private static BotDetectionException failure(JsonObject response, String status) {

        if (STATUS_ERROR.equals(status)) {
            return new BotDetectionException("Bot challenge service answered ERROR: " +
                    getString(response, "errorMessage"));
        }
        return new BotDetectionException("Bot challenge service answered an unknown actionStatus: " + status);
    }

    static JsonObject parseObject(String body) throws BotDetectionException {

        if (StringUtils.isBlank(body)) {
            throw new BotDetectionException("Bot challenge service returned an empty body");
        }
        try {
            JsonElement element = JsonParser.parseString(body);
            if (!element.isJsonObject()) {
                throw new BotDetectionException("Bot challenge service returned a non-object body");
            }
            return element.getAsJsonObject();
        } catch (JsonParseException | IllegalStateException e) {
            throw new BotDetectionException("Bot challenge service returned invalid JSON", e);
        }
    }

    /**
     * Read a response body as UTF-8, refusing anything larger than {@code maxBytes}.
     */
    static String readBounded(HttpEntity entity, int maxBytes) throws IOException {

        if (entity == null) {
            return null;
        }
        if (entity.getContentLength() > maxBytes) {
            throw new IOException("Bot challenge service response is larger than " + maxBytes + " bytes");
        }
        try (InputStream in = entity.getContent()) {
            if (in == null) {
                return null;
            }
            ByteArrayOutputStream out = new ByteArrayOutputStream();
            byte[] buffer = new byte[4096];
            int total = 0;
            int read;
            while ((read = in.read(buffer)) != -1) {
                total += read;
                if (total > maxBytes) {
                    throw new IOException("Bot challenge service response is larger than " + maxBytes + " bytes");
                }
                out.write(buffer, 0, read);
            }
            return new String(out.toByteArray(), StandardCharsets.UTF_8);
        }
    }

    private CloseableHttpClient getHttpClient() {

        CloseableHttpClient client = httpClient;
        if (client == null) {
            synchronized (this) {
                client = httpClient;
                if (client == null) {
                    client = httpClientFactory.get();
                    httpClient = client;
                }
            }
        }
        return client;
    }

    /**
     * Release the HTTP client.
     */
    public void close() {

        CloseableHttpClient client = httpClient;
        httpClient = null;
        if (client != null) {
            try {
                client.close();
            } catch (IOException e) {
                if (log.isDebugEnabled()) {
                    log.debug("Error closing the bot challenge service HTTP client.", e);
                }
            }
        }
    }

    private static String tenantId(String tenantDomain) {

        try {
            return String.valueOf(IdentityTenantUtil.getTenantId(tenantDomain));
        } catch (RuntimeException e) {
            return null;
        }
    }

    private static void addIfPresent(JsonObject json, String name, String value) {

        if (value != null) {
            json.addProperty(name, value);
        }
    }

    private static String getString(JsonObject json, String name) {

        JsonElement value = json.get(name);
        return value == null || value.isJsonNull() || !value.isJsonPrimitive() ? null : value.getAsString();
    }

    /**
     * A failure worth retrying: no connection, a timeout, or an HTTP 5xx.
     */
    static class RetryableException extends Exception {

        private static final long serialVersionUID = -3015632270815437162L;

        RetryableException(String message) {

            super(message);
        }

        RetryableException(String message, Throwable cause) {

            super(message, cause);
        }
    }
}
