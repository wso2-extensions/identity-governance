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

import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import com.sun.net.httpserver.HttpServer;
import org.apache.hc.client5.http.classic.methods.HttpPost;
import org.apache.hc.client5.http.impl.classic.HttpClients;
import org.apache.hc.core5.http.ContentType;
import org.apache.hc.core5.http.io.entity.InputStreamEntity;
import org.apache.hc.core5.http.io.entity.StringEntity;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.BeforeMethod;
import org.testng.annotations.Test;
import org.wso2.carbon.identity.core.util.IdentityTenantUtil;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.io.OutputStream;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import static org.testng.Assert.assertEquals;
import static org.testng.Assert.assertFalse;
import static org.testng.Assert.assertNull;
import static org.testng.Assert.assertTrue;
import static org.testng.Assert.expectThrows;

/**
 * Tests for {@link BotChallengeServiceClient}.
 */
public class BotChallengeServiceClientTest {

    private MockedStatic<IdentityTenantUtil> tenantUtil;
    private HttpServer server;
    private BotChallengeServiceClient client;

    @BeforeMethod
    public void setUp() {

        tenantUtil = Mockito.mockStatic(IdentityTenantUtil.class);
        tenantUtil.when(() -> IdentityTenantUtil.getTenantId("carbon.super")).thenReturn(-1234);
        client = new BotChallengeServiceClient(HttpClients::createDefault);
    }

    @AfterMethod
    public void tearDown() {

        client.close();
        if (server != null) {
            server.stop(0);
            server = null;
        }
        tenantUtil.close();
    }

    private static BotChallengeServiceSettings settings(String uri, Map<String, String> overrides) throws Exception {

        Properties server = new Properties();
        server.setProperty("bot.detection.enabled", "true");
        server.setProperty("bot.detection.allowed_hosts", "localhost,bot.example.com");
        Map<String, String> values = new HashMap<>(BotChallengeServiceConnector.getDefaults());
        values.put(BotChallengeServiceConnector.ENABLE, "true");
        values.put(BotChallengeServiceConnector.ENDPOINT_URI, uri);
        values.putAll(overrides);
        return BotChallengeServiceSettings.resolve(values, BotDetectionConfig.fromProperties(server));
    }

    private static BotDetectionRequest loginRequest() {

        Map<String, List<String>> headers = new HashMap<>();
        headers.put("x-correlation-id", Collections.singletonList("corr-1"));
        headers.put("cookie", Collections.singletonList("JSESSIONID=secret"));
        return new BotDetectionRequest()
                .setFlowType("LOGIN")
                .setSessionId("sdk-1")
                .setTenantDomain("carbon.super")
                .setApplication("My App")
                .setApplicationId("app-1")
                .setClientIp("10.0.0.1")
                .setUserAgent("Mozilla/5.0")
                .setRequestPath("/commonauth")
                .setCorrelationId("corr-1")
                .setHeaders(headers);
    }

    @Test
    public void testDecisionEvent() throws Exception {

        Map<String, String> overrides = new HashMap<>();
        overrides.put(BotChallengeServiceConnector.ALLOWED_HEADERS, "X-Correlation-ID");
        JsonObject json = BotChallengeServiceClient.toJson(BotChallengeServiceClient.EVENT_DECISION, loginRequest(),
                settings("https://bot.example.com/check", overrides));

        assertEquals(json.get("requestId").getAsString(), "corr-1");
        assertEquals(json.get("eventType").getAsString(), "CHALLENGE_DECISION");
        JsonObject event = json.getAsJsonObject("event");
        assertEquals(event.getAsJsonObject("tenant").get("id").getAsString(), "-1234");
        assertEquals(event.getAsJsonObject("tenant").get("name").getAsString(), "carbon.super");
        assertEquals(event.getAsJsonObject("application").get("id").getAsString(), "app-1");
        assertEquals(event.getAsJsonObject("application").get("name").getAsString(), "My App");
        assertEquals(event.getAsJsonObject("flow").get("type").getAsString(), "LOGIN");
        assertEquals(event.getAsJsonObject("flow").get("id").getAsString(), "sdk-1");
        JsonObject request = event.getAsJsonObject("request");
        assertEquals(request.get("clientIp").getAsString(), "10.0.0.1");
        assertEquals(request.get("userAgent").getAsString(), "Mozilla/5.0");
        // Only allowed headers are forwarded.
        assertEquals(request.getAsJsonArray("additionalHeaders").size(), 1);
        JsonObject header = request.getAsJsonArray("additionalHeaders").get(0).getAsJsonObject();
        assertEquals(header.get("name").getAsString(), "x-correlation-id");
        assertEquals(header.getAsJsonArray("value").get(0).getAsString(), "corr-1");
        // No username and no captcha on a decision.
        assertFalse(event.has("user"));
        assertFalse(event.has("captcha"));
    }

    @Test
    public void testVerificationEvent() throws Exception {

        BotDetectionRequest request = loginRequest().setCaptchaToken("tok").setReference("ref-1")
                .setCorrelationId(null);
        JsonObject json = BotChallengeServiceClient.toJson(BotChallengeServiceClient.EVENT_VERIFICATION, request,
                settings("https://bot.example.com/check", Collections.emptyMap()));

        assertEquals(json.get("eventType").getAsString(), "CHALLENGE_VERIFICATION");
        assertEquals(json.get("requestId").getAsString().length(), 36);
        JsonObject event = json.getAsJsonObject("event");
        assertFalse(event.has("user"));
        assertEquals(event.getAsJsonObject("captcha").get("token").getAsString(), "tok");
        assertEquals(event.getAsJsonObject("captcha").get("reference").getAsString(), "ref-1");
        assertEquals(event.getAsJsonObject("request").getAsJsonArray("additionalHeaders").size(), 0);
    }

    @Test
    public void testParseDecision() throws Exception {

        BotDetectionDecision allow = BotChallengeServiceClient.parseDecision(json(
                "{\"actionStatus\":\"SUCCESS\",\"data\":{\"decision\":\"ALLOW\",\"reference\":\"r1\"}}"));
        assertEquals(allow.getAction(), BotDetectionDecision.Action.ALLOW);
        assertEquals(allow.getReference(), "r1");
        assertEquals(BotChallengeServiceClient.parseDecision(json(
                "{\"actionStatus\":\"SUCCESS\",\"data\":{\"decision\":\"captcha\"}}")).getAction(),
                BotDetectionDecision.Action.CAPTCHA);
        // A missing or unknown decision never lets a request through unchallenged.
        assertEquals(BotChallengeServiceClient.parseDecision(json("{\"actionStatus\":\"SUCCESS\"}")).getAction(),
                BotDetectionDecision.Action.CAPTCHA);
        assertEquals(BotChallengeServiceClient.parseDecision(json(
                "{\"actionStatus\":\"SUCCESS\",\"data\":{\"decision\":\"BLOCK\"}}")).getAction(),
                BotDetectionDecision.Action.CAPTCHA);
        assertEquals(BotChallengeServiceClient.parseDecision(json(
                "{\"actionStatus\":\"FAILED\",\"failureReason\":\"bot\"}")).getAction(),
                BotDetectionDecision.Action.BLOCK);
        expectThrows(BotDetectionException.class, () -> BotChallengeServiceClient.parseDecision(json(
                "{\"actionStatus\":\"ERROR\",\"errorMessage\":\"down\"}")));
        expectThrows(BotDetectionException.class, () -> BotChallengeServiceClient.parseDecision(json(
                "{\"actionStatus\":\"INCOMPLETE\"}")));
    }

    @Test
    public void testParseVerification() throws Exception {

        assertTrue(BotChallengeServiceClient.parseVerification(json("{\"actionStatus\":\"SUCCESS\"}")));
        assertFalse(BotChallengeServiceClient.parseVerification(json("{\"actionStatus\":\"FAILED\"}")));
        expectThrows(BotDetectionException.class, () -> BotChallengeServiceClient.parseVerification(json(
                "{\"actionStatus\":\"ERROR\"}")));
        expectThrows(BotDetectionException.class, () -> BotChallengeServiceClient.parseVerification(json("{}")));
    }

    @Test
    public void testParseObject() {

        expectThrows(BotDetectionException.class, () -> BotChallengeServiceClient.parseObject(""));
        expectThrows(BotDetectionException.class, () -> BotChallengeServiceClient.parseObject("not json"));
        expectThrows(BotDetectionException.class, () -> BotChallengeServiceClient.parseObject("[1]"));
    }

    @Test
    public void testAuthentication() throws Exception {

        Map<String, String> basic = new HashMap<>();
        basic.put(BotChallengeServiceConnector.AUTH_TYPE, "BASIC");
        basic.put(BotChallengeServiceConnector.AUTH_USERNAME, "user");
        basic.put(BotChallengeServiceConnector.AUTH_SECRET, "pass");
        HttpPost post = new HttpPost("https://bot.example.com/check");
        BotChallengeServiceClient.addAuthentication(post, settings("https://bot.example.com/check", basic));
        assertEquals(post.getFirstHeader("Authorization").getValue(), "Basic dXNlcjpwYXNz");

        Map<String, String> bearer = new HashMap<>();
        bearer.put(BotChallengeServiceConnector.AUTH_TYPE, "BEARER");
        bearer.put(BotChallengeServiceConnector.AUTH_SECRET, "tkn");
        post = new HttpPost("https://bot.example.com/check");
        BotChallengeServiceClient.addAuthentication(post, settings("https://bot.example.com/check", bearer));
        assertEquals(post.getFirstHeader("Authorization").getValue(), "Bearer tkn");

        Map<String, String> apiKey = new HashMap<>();
        apiKey.put(BotChallengeServiceConnector.AUTH_TYPE, "API_KEY");
        apiKey.put(BotChallengeServiceConnector.AUTH_USERNAME, "X-API-Key");
        apiKey.put(BotChallengeServiceConnector.AUTH_SECRET, "k1");
        post = new HttpPost("https://bot.example.com/check");
        BotChallengeServiceClient.addAuthentication(post, settings("https://bot.example.com/check", apiKey));
        assertEquals(post.getFirstHeader("X-API-Key").getValue(), "k1");

        post = new HttpPost("https://bot.example.com/check");
        BotChallengeServiceClient.addAuthentication(post, settings("https://bot.example.com/check",
                Collections.emptyMap()));
        assertNull(post.getFirstHeader("Authorization"));
    }

    @Test
    public void testReadBody() throws Exception {

        char[] big = new char[BotChallengeServiceClient.MAX_RESPONSE_BYTES + 1];
        Arrays.fill(big, 'x');
        expectThrows(IOException.class, () -> BotChallengeServiceClient.readBody(
                new StringEntity(new String(big), ContentType.TEXT_PLAIN)));
        // Without a declared length, the body is still cut off at the limit.
        expectThrows(IOException.class, () -> BotChallengeServiceClient.readBody(new InputStreamEntity(
                new ByteArrayInputStream(new String(big).getBytes(StandardCharsets.UTF_8)), -1,
                ContentType.TEXT_PLAIN)));
        assertEquals(BotChallengeServiceClient.readBody(new StringEntity("ok", ContentType.TEXT_PLAIN)), "ok");
        assertNull(BotChallengeServiceClient.readBody(null));
    }

    @Test
    public void testDecideOverHttp() throws Exception {

        AtomicReference<String> body = new AtomicReference<>();
        AtomicReference<String> apiKey = new AtomicReference<>();
        String uri = serve(200, "{\"actionStatus\":\"SUCCESS\",\"data\":{\"decision\":\"ALLOW\",\"reference\":\"r9\"}}",
                null, body, apiKey);
        Map<String, String> auth = new HashMap<>();
        auth.put(BotChallengeServiceConnector.AUTH_TYPE, "API_KEY");
        auth.put(BotChallengeServiceConnector.AUTH_USERNAME, "X-API-Key");
        auth.put(BotChallengeServiceConnector.AUTH_SECRET, "k1");

        BotDetectionDecision decision = client.decide(settings(uri, auth), loginRequest());

        assertEquals(decision.getAction(), BotDetectionDecision.Action.ALLOW);
        assertEquals(decision.getReference(), "r9");
        assertEquals(apiKey.get(), "k1");
        assertEquals(JsonParser.parseString(body.get()).getAsJsonObject().get("eventType").getAsString(),
                "CHALLENGE_DECISION");
    }

    @Test
    public void testErrorStatusWith4xxIsAFailure() throws Exception {

        String uri = serve(400, "{\"actionStatus\":\"ERROR\",\"errorMessage\":\"bad\"}", null, null, null);

        expectThrows(BotDetectionException.class, () -> client.verify(settings(uri, Collections.emptyMap()),
                loginRequest().setCaptchaToken("t")));
    }

    @Test
    public void testServerErrorIsRetriedAsConfigured() throws Exception {

        AtomicInteger calls = new AtomicInteger();
        String uri = serve(500, "{}", calls, null, null);

        // No retries by default.
        expectThrows(BotDetectionException.class, () -> client.verify(settings(uri, Collections.emptyMap()),
                loginRequest().setCaptchaToken("t")));
        assertEquals(calls.get(), 1);

        calls.set(0);
        Map<String, String> retries = new HashMap<>();
        retries.put(BotChallengeServiceConnector.RETRY_COUNT, "2");
        expectThrows(BotDetectionException.class, () -> client.verify(settings(uri, retries),
                loginRequest().setCaptchaToken("t")));
        assertEquals(calls.get(), 3);
    }

    @Test
    public void testErrorAnswerIsNotRetried() throws Exception {

        AtomicInteger calls = new AtomicInteger();
        String uri = serve(400, "{\"actionStatus\":\"ERROR\",\"errorMessage\":\"bad\"}", calls, null, null);
        Map<String, String> retries = new HashMap<>();
        retries.put(BotChallengeServiceConnector.RETRY_COUNT, "2");

        expectThrows(BotDetectionException.class, () -> client.decide(settings(uri, retries), loginRequest()));
        assertEquals(calls.get(), 1);
    }

    @Test
    public void testOversizedResponseIsAFailure() throws Exception {

        char[] big = new char[BotChallengeServiceClient.MAX_RESPONSE_BYTES + 10];
        Arrays.fill(big, 'x');
        String uri = serve(200, "{\"actionStatus\":\"SUCCESS\",\"pad\":\"" + new String(big) + "\"}", null, null,
                null);

        expectThrows(BotDetectionException.class, () -> client.decide(settings(uri, Collections.emptyMap()),
                loginRequest()));
    }

    private String serve(int status, String response, AtomicInteger calls, AtomicReference<String> body,
                         AtomicReference<String> apiKey) throws IOException {

        server = HttpServer.create(new InetSocketAddress("localhost", 0), 0);
        server.createContext("/check", exchange -> {
            if (calls != null) {
                calls.incrementAndGet();
            }
            if (body != null) {
                body.set(new String(readAll(exchange.getRequestBody()), StandardCharsets.UTF_8));
            }
            if (apiKey != null) {
                apiKey.set(exchange.getRequestHeaders().getFirst("X-API-Key"));
            }
            byte[] bytes = response.getBytes(StandardCharsets.UTF_8);
            exchange.getResponseHeaders().add("Content-Type", "application/json");
            exchange.sendResponseHeaders(status, bytes.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(bytes);
            }
        });
        server.start();
        return "http://localhost:" + server.getAddress().getPort() + "/check";
    }

    private static byte[] readAll(java.io.InputStream in) throws IOException {

        java.io.ByteArrayOutputStream out = new java.io.ByteArrayOutputStream();
        byte[] buffer = new byte[4096];
        int read;
        while ((read = in.read(buffer)) != -1) {
            out.write(buffer, 0, read);
        }
        return out.toByteArray();
    }

    private static JsonObject json(String value) {

        return JsonParser.parseString(value).getAsJsonObject();
    }
}
