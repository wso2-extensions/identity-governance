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

import com.google.gson.JsonObject;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;
import org.wso2.carbon.identity.captcha.botdetection.BotDetectionDecision;
import org.wso2.carbon.identity.captcha.botdetection.BotDetectionException;
import org.wso2.carbon.identity.captcha.botdetection.BotDetectionRequest;

import java.io.IOException;

import static org.testng.Assert.assertEquals;
import static org.testng.Assert.assertTrue;

/**
 * Tests for {@link HttpBotDetectionDecisionProvider}.
 */
public class HttpBotDetectionDecisionProviderTest {

    @DataProvider
    public Object[][] responses() {

        return new Object[][]{
                {"{\"action\":\"allow\",\"ref\":\"r1\"}", BotDetectionDecision.Action.ALLOW, "r1"},
                {"{\"action\":\"captcha\"}", BotDetectionDecision.Action.CAPTCHA, null},
                {"{\"action\":\"block\",\"ref\":\"r3\"}", BotDetectionDecision.Action.BLOCK, "r3"},
                {"{\"action\":\"unknown-yet\"}", BotDetectionDecision.Action.CAPTCHA, null},
                {"{\"ref\":\"r5\"}", BotDetectionDecision.Action.CAPTCHA, "r5"},
                {"{\"action\":null}", BotDetectionDecision.Action.CAPTCHA, null},
        };
    }

    @Test(dataProvider = "responses")
    public void testParseDecision(String body, BotDetectionDecision.Action action, String reference)
            throws IOException {

        BotDetectionDecision decision = HttpBotDetectionDecisionProvider.parseDecision(body);
        assertEquals(decision.getAction(), action);
        assertEquals(decision.getReference(), reference);
    }

    @DataProvider
    public Object[][] invalidResponses() {

        return new Object[][]{{null}, {""}, {"not json"}, {"[1,2]"}, {"\"allow\""}};
    }

    @Test(dataProvider = "invalidResponses", expectedExceptions = IOException.class)
    public void testParseInvalidDecision(String body) throws IOException {

        HttpBotDetectionDecisionProvider.parseDecision(body);
    }

    @Test
    public void testRequestBody() {

        BotDetectionRequest request = new BotDetectionRequest()
                .setFlowType("LOGIN")
                .setSessionId("sdk-1")
                .setTenantDomain("carbon.super")
                .setApplication("My Account")
                .setClientIp("203.0.113.7")
                .setUserAgent("ua")
                .setCorrelationId("corr-1")
                .setRequestPath("/commonauth");

        JsonObject json = HttpBotDetectionDecisionProvider.toJson(request);

        assertEquals(json.get("sessionId").getAsString(), "sdk-1");
        assertEquals(json.get("ip").getAsString(), "203.0.113.7");
        assertEquals(json.get("userAgent").getAsString(), "ua");
        assertEquals(json.get("path").getAsString(), "/commonauth");
        assertEquals(json.get("app").getAsString(), "My Account");
        assertEquals(json.get("correlationId").getAsString(), "corr-1");
        assertEquals(json.get("flowType").getAsString(), "LOGIN");
        assertEquals(json.get("tenant").getAsString(), "carbon.super");
        assertTrue(json.get("username") == null || json.get("username").isJsonNull());
    }

    @DataProvider
    public Object[][] verificationResponses() {

        return new Object[][]{
                {"{\"action\":\"allow\"}", BotDetectionDecision.Action.ALLOW},
                {"{\"action\":\"BLOCK\",\"siteverify\":{\"success\":false}}", BotDetectionDecision.Action.BLOCK},
        };
    }

    @Test(dataProvider = "verificationResponses")
    public void testParseVerification(String body, BotDetectionDecision.Action action) throws IOException {

        assertEquals(HttpBotDetectionDecisionProvider.parseVerification(body).getAction(), action);
    }

    @DataProvider
    public Object[][] invalidVerificationResponses() {

        return new Object[][]{{"{\"action\":\"captcha\"}"}, {"{}"}, {"{\"action\":null}"}, {"not json"}, {""}};
    }

    @Test(dataProvider = "invalidVerificationResponses", expectedExceptions = IOException.class)
    public void testParseInvalidVerification(String body) throws IOException {

        HttpBotDetectionDecisionProvider.parseVerification(body);
    }

    @Test
    public void testVerifyRequestBodyCarriesTokenAndReference() {

        JsonObject json = HttpBotDetectionDecisionProvider.toJson(new BotDetectionRequest()
                .setSessionId("sdk-1").setReference("ref-9").setCaptchaToken("tok-1"));

        assertEquals(json.get("ref").getAsString(), "ref-9");
        assertEquals(json.get("captchaToken").getAsString(), "tok-1");
    }

    @Test
    public void testVerifyWithoutVerifyUrlLeavesItToIs() throws BotDetectionException {

        // Not initialised and no verify_url: the provider doesn't verify, so IS falls back to Google.
        assertEquals(new HttpBotDetectionDecisionProvider().verify(new BotDetectionRequest()), null);
    }

    @DataProvider
    public Object[][] validationResponses() {

        return new Object[][]{
                {"{\"valid\":true}", BotDetectionDecision.Action.ALLOW},
                {"{\"valid\":false,\"reason\":\"expired\"}", BotDetectionDecision.Action.BLOCK},
        };
    }

    @Test(dataProvider = "validationResponses")
    public void testParseValidation(String body, BotDetectionDecision.Action action) throws IOException {

        assertEquals(HttpBotDetectionDecisionProvider.parseValidation(body).getAction(), action);
    }

    @DataProvider
    public Object[][] invalidValidationResponses() {

        return new Object[][]{{"{}"}, {"{\"valid\":\"true\"}"}, {"{\"valid\":null}"}, {"[true]"}, {"nope"}, {""}};
    }

    @Test(dataProvider = "invalidValidationResponses", expectedExceptions = IOException.class)
    public void testParseInvalidValidation(String body) throws IOException {

        HttpBotDetectionDecisionProvider.parseValidation(body);
    }

    @Test
    public void testValidateWithoutValidateUrlLeavesItToIs() throws BotDetectionException {

        assertEquals(new HttpBotDetectionDecisionProvider().validateToken(new BotDetectionRequest()), null);
    }

    @Test(expectedExceptions = BotDetectionException.class)
    public void testAssessWithoutUrlFails() throws BotDetectionException {

        // Not initialised: no endpoint configured, so the call fails before any HTTP request.
        new HttpBotDetectionDecisionProvider().decide(new BotDetectionRequest());
    }

    @Test
    public void testName() {

        assertEquals(new HttpBotDetectionDecisionProvider().getName(), "http");
    }
}
