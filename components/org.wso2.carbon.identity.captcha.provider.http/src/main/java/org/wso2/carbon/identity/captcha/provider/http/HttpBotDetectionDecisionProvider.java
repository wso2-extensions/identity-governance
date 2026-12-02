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

package org.wso2.carbon.identity.captcha.provider.http;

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
import org.apache.hc.core5.http.io.entity.StringEntity;
import org.apache.hc.core5.util.Timeout;
import org.wso2.carbon.identity.captcha.botdetection.BotDetectionDecision;
import org.wso2.carbon.identity.captcha.botdetection.BotDetectionException;
import org.wso2.carbon.identity.captcha.botdetection.BotDetectionDecisionProvider;
import org.wso2.carbon.identity.captcha.botdetection.BotDetectionRequest;
import org.wso2.carbon.utils.httpclient5.HTTPClientUtils;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.net.URI;
import java.net.URISyntaxException;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.List;
import java.util.Map;

/**
 * Bot detection decision provider that calls an external decision service over HTTP. Selected with
 * {@code [bot_detection] provider = "http"}.
 * <p>
 * Contract:
 * <pre>
 * POST {url}   (header {api_key_header}: {api_key}, when an API key is configured)
 * {"sessionId", "ip", "userAgent", "path", "app", "username", "correlationId", "flowType", "tenant"}
 * -&gt; {"action": "allow" | "captcha" | "block", "ref": "..."}
 *
 * POST {verify_url}   (same header)
 * the same fields + "ref" (from the decision) + "captchaToken" (the g-recaptcha-response)
 * -&gt; {"action": "allow" | "block"}
 *
 * POST {validate_url}   (same header)
 * the client details + "captchaToken", with no session or "ref"
 * -&gt; {"valid": true | false}
 * </pre>
 * The decision service verifies the token with the captcha provider using the secret it holds; IS doesn't call
 * Google when {@code verify_url} is set.
 * Configuration, under {@code [bot_detection.http]} in deployment.toml: {@code url} (required), {@code verify_url}
 * and {@code validate_url} (without them IS checks tokens with Google itself), {@code api_key}, {@code api_key_header} (default X-API-Key) and
 * {@code timeout_ms} (default 1000).
 */
public class HttpBotDetectionDecisionProvider implements BotDetectionDecisionProvider {

    public static final String NAME = "http";

    static final String URL = "url";
    static final String VERIFY_URL = "verify_url";
    static final String VALIDATE_URL = "validate_url";
    static final String API_KEY = "api_key";
    static final String API_KEY_HEADER = "api_key_header";
    static final String TIMEOUT_MS = "timeout_ms";

    private static final Log log = LogFactory.getLog(HttpBotDetectionDecisionProvider.class);
    private static final String DEFAULT_API_KEY_HEADER = "X-API-Key";
    private static final int DEFAULT_TIMEOUT_MS = 1000;
    /** Largest response body read from the decision service. Anything larger is treated as a failed call. */
    static final int MAX_RESPONSE_BYTES = 64 * 1024;
    private static final List<String> LOCAL_HOSTS = Arrays.asList("localhost", "127.0.0.1", "[::1]", "::1");

    private volatile String url;
    private volatile String verifyUrl;
    private volatile String validateUrl;
    private volatile String apiKey;
    private volatile String apiKeyHeader = DEFAULT_API_KEY_HEADER;
    private volatile int timeoutMs = DEFAULT_TIMEOUT_MS;
    private volatile CloseableHttpClient httpClient;

    @Override
    public String getName() {

        return NAME;
    }

    @Override
    public void init(Map<String, String> properties) {

        url = StringUtils.trimToNull(properties.get(URL));
        verifyUrl = StringUtils.trimToNull(properties.get(VERIFY_URL));
        validateUrl = StringUtils.trimToNull(properties.get(VALIDATE_URL));
        apiKey = StringUtils.trimToNull(properties.get(API_KEY));
        apiKeyHeader = StringUtils.defaultIfBlank(properties.get(API_KEY_HEADER), DEFAULT_API_KEY_HEADER);
        timeoutMs = parseTimeout(properties.get(TIMEOUT_MS));

        Timeout timeout = Timeout.ofMilliseconds(timeoutMs);
        RequestConfig requestConfig = RequestConfig.custom()
                .setConnectionRequestTimeout(timeout)
                .setConnectTimeout(timeout)
                .setResponseTimeout(timeout)
                .build();
        close();
        httpClient = HTTPClientUtils.createClientWithCustomHostnameVerifier()
                .setDefaultRequestConfig(requestConfig)
                .build();

        for (String[] setting : new String[][]{{URL, url}, {VERIFY_URL, verifyUrl}, {VALIDATE_URL, validateUrl}}) {
            if (setting[1] != null && !isAllowedUrl(setting[1])) {
                log.error("[bot_detection.http] " + setting[0] + " must use HTTPS (plain HTTP is allowed only for " +
                        "localhost): " + setting[1] + ". Calls to it will fail and the failure policy applies.");
            }
        }
        if (url == null) {
            log.warn("HTTP bot detection decision provider has no [bot_detection.http] url configured. Every " +
                    "request will get the bot detection failure policy.");
        } else {
            log.info("HTTP bot detection decision provider initialised with endpoint " + url + ", " +
                    (verifyUrl == null ? "no verify endpoint (IS verifies tokens with Google)" :
                            "verify endpoint " + verifyUrl) + ", " +
                    (validateUrl == null ? "no validate endpoint" : "validate endpoint " + validateUrl) +
                    " and a timeout of " + timeoutMs + " ms.");
        }
    }

    @Override
    public BotDetectionDecision decide(BotDetectionRequest request) throws BotDetectionException {

        if (url == null || httpClient == null) {
            throw new BotDetectionException("The HTTP decision provider has no endpoint configured.");
        }

        return post(url, toJson(request), HttpBotDetectionDecisionProvider::parseDecision, "decision");
    }

    @Override
    public BotDetectionDecision verify(BotDetectionRequest request) throws BotDetectionException {

        if (verifyUrl == null) {
            // No verify endpoint configured: IS verifies the token with Google itself.
            return null;
        }
        if (httpClient == null) {
            throw new BotDetectionException("The HTTP decision provider is not initialised.");
        }
        return post(verifyUrl, toJson(request), HttpBotDetectionDecisionProvider::parseVerification,
                "verification");
    }

    @Override
    public Boolean validateToken(BotDetectionRequest request) throws BotDetectionException {

        if (validateUrl == null) {
            // No validate endpoint configured: IS checks the token with Google itself.
            return null;
        }
        if (httpClient == null) {
            throw new BotDetectionException("The HTTP decision provider is not initialised.");
        }
        BotDetectionDecision result = post(validateUrl, toJson(request),
                HttpBotDetectionDecisionProvider::parseValidation, "token validation");
        return result.getAction() == BotDetectionDecision.Action.ALLOW;
    }

    private BotDetectionDecision post(String endpoint, JsonObject json, BodyParser parser, String callName)
            throws BotDetectionException {

        if (!isAllowedUrl(endpoint)) {
            throw new BotDetectionException("Decision service " + callName + " URL must use HTTPS: " + endpoint);
        }
        HttpPost httpPost = new HttpPost(endpoint);
        if (apiKey != null) {
            httpPost.setHeader(apiKeyHeader, apiKey);
        }
        httpPost.setEntity(new StringEntity(json.toString(), ContentType.APPLICATION_JSON));

        try {
            return httpClient.execute(httpPost, response -> {
                String body = readBounded(response.getEntity(), MAX_RESPONSE_BYTES);
                if (response.getCode() < 200 || response.getCode() >= 300) {
                    throw new IOException("Decision service " + callName + " endpoint returned HTTP " + response.getCode());
                }
                return parser.parse(body);
            });
        } catch (IOException e) {
            throw new BotDetectionException("Decision service " + callName + " call failed: " + e.getMessage(), e);
        }
    }

    /**
     * HTTPS URLs are allowed; plain HTTP only to a loopback host, for local testing.
     *
     * @param value URL.
     * @return True if IS may call it.
     */
    static boolean isAllowedUrl(String value) {

        if (StringUtils.isBlank(value)) {
            return false;
        }
        try {
            URI uri = new URI(value.trim());
            String scheme = uri.getScheme() == null ? "" : uri.getScheme().toLowerCase();
            if ("https".equals(scheme)) {
                return uri.getHost() != null;
            }
            return "http".equals(scheme) && uri.getHost() != null && LOCAL_HOSTS.contains(uri.getHost().toLowerCase());
        } catch (URISyntaxException e) {
            return false;
        }
    }

    /**
     * Read a response body as UTF-8, refusing anything larger than {@code maxBytes}.
     *
     * @param entity   Response entity, may be null.
     * @param maxBytes Largest body accepted.
     * @return Body, or null when there is none.
     * @throws IOException If the body is larger than allowed or can't be read.
     */
    static String readBounded(HttpEntity entity, int maxBytes) throws IOException {

        if (entity == null) {
            return null;
        }
        if (entity.getContentLength() > maxBytes) {
            throw new IOException("Decision service response is larger than " + maxBytes + " bytes");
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
                    throw new IOException("Decision service response is larger than " + maxBytes + " bytes");
                }
                out.write(buffer, 0, read);
            }
            return new String(out.toByteArray(), StandardCharsets.UTF_8);
        }
    }

    /**
     * Parses a response body into a decision.
     */
    @FunctionalInterface
    interface BodyParser {

        BotDetectionDecision parse(String body) throws IOException;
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
                    log.debug("Error closing the HTTP client.", e);
                }
            }
        }
    }

    static JsonObject toJson(BotDetectionRequest request) {

        JsonObject json = new JsonObject();
        json.addProperty("sessionId", request.getSessionId());
        json.addProperty("ip", request.getClientIp());
        json.addProperty("userAgent", request.getUserAgent());
        json.addProperty("path", request.getRequestPath());
        json.addProperty("app", request.getApplication());
        json.addProperty("username", request.getUsername());
        json.addProperty("correlationId", request.getCorrelationId());
        json.addProperty("flowType", request.getFlowType());
        json.addProperty("tenant", request.getTenantDomain());
        if (request.getReference() != null) {
            json.addProperty("ref", request.getReference());
        }
        if (request.getCaptchaToken() != null) {
            json.addProperty("captchaToken", request.getCaptchaToken());
        }
        return json;
    }

    /**
     * Parse {"action": "...", "ref": "..."}. A missing or unknown action counts as captcha.
     */
    static BotDetectionDecision parseDecision(String body) throws IOException {

        if (StringUtils.isBlank(body)) {
            throw new IOException("Decision service returned an empty body");
        }
        try {
            JsonElement element = JsonParser.parseString(body);
            if (!element.isJsonObject()) {
                throw new IOException("Decision service returned a non-object body");
            }
            JsonObject json = element.getAsJsonObject();
            String action = getString(json, "action");
            String reference = getString(json, "ref");
            BotDetectionDecision.Action parsed = BotDetectionDecision.Action.fromValue(action);
            if (log.isDebugEnabled() && !parsed.name().equalsIgnoreCase(String.valueOf(action))) {
                log.debug("Decision service returned action '" + action + "'; treating it as " + parsed);
            }
            return new BotDetectionDecision(parsed, reference);
        } catch (JsonParseException | IllegalStateException e) {
            throw new IOException("Decision service returned invalid JSON", e);
        }
    }

    /**
     * Parse {"action": "allow" | "block"}. Any other answer is an error, so the submit is rejected by default.
     */
    static BotDetectionDecision parseVerification(String body) throws IOException {

        BotDetectionDecision parsed = parseDecision(body);
        JsonElement action = JsonParser.parseString(body).getAsJsonObject().get("action");
        String value = action == null || action.isJsonNull() ? null : action.getAsString();
        if ("allow".equalsIgnoreCase(StringUtils.trim(value))) {
            return new BotDetectionDecision(BotDetectionDecision.Action.ALLOW, parsed.getReference());
        }
        if ("block".equalsIgnoreCase(StringUtils.trim(value))) {
            return new BotDetectionDecision(BotDetectionDecision.Action.BLOCK, parsed.getReference());
        }
        throw new IOException("Decision service verification endpoint returned an unknown action: " + value);
    }

    /**
     * Parse {"valid": true | false} into ALLOW or BLOCK. A missing or non-boolean "valid" is an error.
     */
    static BotDetectionDecision parseValidation(String body) throws IOException {

        if (StringUtils.isBlank(body)) {
            throw new IOException("Decision service returned an empty token validation body");
        }
        try {
            JsonElement element = JsonParser.parseString(body);
            JsonElement valid = element.isJsonObject() ? element.getAsJsonObject().get("valid") : null;
            if (valid == null || !valid.isJsonPrimitive() || !valid.getAsJsonPrimitive().isBoolean()) {
                throw new IOException("Decision service token validation has no boolean \"valid\"");
            }
            return BotDetectionDecision.of(valid.getAsBoolean() ? BotDetectionDecision.Action.ALLOW :
                    BotDetectionDecision.Action.BLOCK);
        } catch (JsonParseException | IllegalStateException e) {
            throw new IOException("Decision service returned invalid JSON for token validation", e);
        }
    }

    private static String getString(JsonObject json, String name) {

        JsonElement value = json.get(name);
        return value == null || value.isJsonNull() ? null : value.getAsString();
    }

    private static int parseTimeout(String value) {

        if (StringUtils.isBlank(value)) {
            return DEFAULT_TIMEOUT_MS;
        }
        try {
            int parsed = Integer.parseInt(value.trim());
            return parsed > 0 ? parsed : DEFAULT_TIMEOUT_MS;
        } catch (NumberFormatException e) {
            log.warn("Invalid [bot_detection.http] timeout_ms '" + value + "'. Using " + DEFAULT_TIMEOUT_MS +
                    " ms.");
            return DEFAULT_TIMEOUT_MS;
        }
    }
}
