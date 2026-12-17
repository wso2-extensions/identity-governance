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

import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.util.Arrays;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.Map;
import java.util.Properties;

import static org.testng.Assert.assertEquals;
import static org.testng.Assert.assertFalse;
import static org.testng.Assert.assertNull;
import static org.testng.Assert.assertTrue;

/**
 * Tests for {@link BotChallengeServiceSettings}.
 */
public class BotChallengeServiceSettingsTest {

    private static BotDetectionConfig server(String allowedHosts, String maxTimeoutMs) {

        Properties properties = new Properties();
        properties.setProperty("bot.detection.enabled", "true");
        properties.setProperty("bot.detection.allowed_hosts", allowedHosts);
        if (maxTimeoutMs != null) {
            properties.setProperty("bot.detection.max_timeout_ms", maxTimeoutMs);
        }
        return BotDetectionConfig.fromProperties(properties);
    }

    private static Map<String, String> org(String uri) {

        Map<String, String> values = new HashMap<>(BotChallengeServiceConnector.getDefaults());
        values.put(BotChallengeServiceConnector.ENABLE, "true");
        values.put(BotChallengeServiceConnector.ENDPOINT_URI, uri);
        return values;
    }

    @Test
    public void testOffWhenOrganizationHasNotEnabledIt() throws Exception {

        Map<String, String> values = new HashMap<>(BotChallengeServiceConnector.getDefaults());
        assertNull(BotChallengeServiceSettings.resolve(values, server("bot.example.com", null)));
    }

    @Test
    public void testOffWhenServerHasNotEnabledIt() throws Exception {

        assertNull(BotChallengeServiceSettings.resolve(org("https://bot.example.com/check"),
                BotDetectionConfig.disabled()));
    }

    @Test
    public void testFullSettings() throws Exception {

        Map<String, String> values = org("https://Bot.Example.com/check");
        values.put(BotChallengeServiceConnector.AUTH_TYPE, "api_key");
        values.put(BotChallengeServiceConnector.AUTH_USERNAME, "X-API-Key");
        values.put(BotChallengeServiceConnector.AUTH_SECRET, "s3cret");
        values.put(BotChallengeServiceConnector.ALLOWED_HEADERS, "X-Correlation-ID, x-edge-score");
        values.put(BotChallengeServiceConnector.TIMEOUT_MS, "800");
        values.put(BotChallengeServiceConnector.RETRY_COUNT, "2");
        values.put(BotChallengeServiceConnector.ALLOW_ON_ERROR, "true");

        BotChallengeServiceSettings settings = BotChallengeServiceSettings.resolve(values,
                server("bot.example.com", null));

        assertEquals(settings.getEndpoint().toString(), "https://Bot.Example.com/check");
        assertEquals(settings.getAuthType(), BotChallengeServiceSettings.AuthType.API_KEY);
        assertEquals(settings.getAuthUsername(), "X-API-Key");
        assertEquals(settings.getAuthSecret(), "s3cret");
        assertEquals(settings.getAllowedHeaders(),
                new LinkedHashSet<>(Arrays.asList("x-correlation-id", "x-edge-score")));
        assertEquals(settings.getTimeoutMs(), 800);
        assertEquals(settings.getRetryCount(), 2);
        assertTrue(settings.isAllowOnError());
    }

    @Test
    public void testDefaults() throws Exception {

        BotChallengeServiceSettings settings = BotChallengeServiceSettings.resolve(
                org("https://bot.example.com/check"), server("bot.example.com", null));

        assertEquals(settings.getAuthType(), BotChallengeServiceSettings.AuthType.NONE);
        assertNull(settings.getAuthUsername());
        assertNull(settings.getAuthSecret());
        assertTrue(settings.getAllowedHeaders().isEmpty());
        assertEquals(settings.getTimeoutMs(), 1000);
        assertEquals(settings.getRetryCount(), 0);
        assertFalse(settings.isAllowOnError());
    }

    @Test
    public void testRetryCountIsCapped() throws Exception {

        Map<String, String> values = org("https://bot.example.com/check");
        values.put(BotChallengeServiceConnector.RETRY_COUNT, "50");
        assertEquals(BotChallengeServiceSettings.resolve(values, server("bot.example.com", null)).getRetryCount(), 3);
        values.put(BotChallengeServiceConnector.RETRY_COUNT, "lots");
        assertEquals(BotChallengeServiceSettings.resolve(values, server("bot.example.com", null)).getRetryCount(), 0);
    }

    @Test
    public void testTimeoutIsCappedByServer() throws Exception {

        Map<String, String> values = org("https://bot.example.com/check");
        values.put(BotChallengeServiceConnector.TIMEOUT_MS, "60000");

        assertEquals(BotChallengeServiceSettings.resolve(values, server("bot.example.com", "2000")).getTimeoutMs(),
                2000);
    }

    @Test
    public void testPlainHttpAllowedForAllowedLoopback() throws Exception {

        BotChallengeServiceSettings settings = BotChallengeServiceSettings.resolve(
                org("http://localhost:8099/bot-challenge"), server("localhost", null));

        assertEquals(settings.getEndpoint().getPort(), 8099);
    }

    @DataProvider
    public Object[][] unusableSettings() {

        return new Object[][]{
                {"none", "NONE", null, null},                                   // no endpoint
                {"http://bot.example.com/check", "NONE", null, null},          // plain HTTP, not loopback
                {"https://other.example.com/check", "NONE", null, null},       // host not allowed
                {"not a url", "NONE", null, null},
                {"https://bot.example.com/check", "DIGEST", null, null},       // unknown auth type
                {"https://bot.example.com/check", "BASIC", "none", "pw"},      // BASIC without username
                {"https://bot.example.com/check", "BEARER", null, "none"},     // BEARER without token
                {"https://bot.example.com/check", "API_KEY", "X-API-Key", "none"}
        };
    }

    @Test(dataProvider = "unusableSettings", expectedExceptions = BotDetectionException.class)
    public void testUnusableSettingsAreRejected(String uri, String authType, String username, String secret)
            throws Exception {

        Map<String, String> values = org(uri);
        values.put(BotChallengeServiceConnector.AUTH_TYPE, authType);
        if (username != null) {
            values.put(BotChallengeServiceConnector.AUTH_USERNAME, username);
        }
        if (secret != null) {
            values.put(BotChallengeServiceConnector.AUTH_SECRET, secret);
        }
        BotChallengeServiceSettings.resolve(values, server("bot.example.com", null));
    }

    @Test(expectedExceptions = BotDetectionException.class)
    public void testNoHostAllowedWhenAllowListIsEmpty() throws Exception {

        BotChallengeServiceSettings.resolve(org("https://bot.example.com/check"), server("", null));
    }
}
