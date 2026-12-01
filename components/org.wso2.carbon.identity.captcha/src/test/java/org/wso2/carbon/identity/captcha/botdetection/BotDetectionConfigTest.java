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

import java.util.Properties;

import static org.testng.Assert.assertEquals;
import static org.testng.Assert.assertFalse;
import static org.testng.Assert.assertNull;
import static org.testng.Assert.assertTrue;

/**
 * Tests for {@link BotDetectionConfig} and {@link BotDetectionDecision}.
 */
public class BotDetectionConfigTest {

    @Test
    public void testFullConfiguration() {

        Properties properties = new Properties();
        properties.setProperty("bot.detection.enabled", "true");
        properties.setProperty("bot.detection.provider", "http");
        properties.setProperty("bot.detection.on_error", "block");
        properties.setProperty("bot.detection.on_verify_error", "allow");
        properties.setProperty("bot.detection.correlation_header", "X-Request-Id");
        properties.setProperty("bot.detection.send_username", "true");
        properties.setProperty("bot.detection.http.url", " http://localhost:8099/bot/assess ");
        properties.setProperty("bot.detection.http.timeout_ms", "500");
        properties.setProperty("bot.detection.other.url", "http://ignored");
        properties.setProperty("recaptcha.enabled", "true");

        BotDetectionConfig config = BotDetectionConfig.fromProperties(properties);

        assertTrue(config.isEnabled());
        assertEquals(config.getProviderName(), "http");
        assertEquals(config.getOnError(), BotDetectionDecision.Action.BLOCK);
        assertTrue(config.isAllowOnVerifyError());
        assertEquals(config.getCorrelationHeader(), "X-Request-Id");
        assertTrue(config.isSendUsername());
        assertEquals(config.getProviderProperties().size(), 2);
        assertEquals(config.getProviderProperties().get("url"), "http://localhost:8099/bot/assess");
        assertEquals(config.getProviderProperties().get("timeout_ms"), "500");
    }

    @Test
    public void testDefaults() {

        Properties properties = new Properties();
        properties.setProperty("bot.detection.enabled", "true");
        properties.setProperty("bot.detection.provider", "http");

        BotDetectionConfig config = BotDetectionConfig.fromProperties(properties);

        assertTrue(config.isEnabled());
        assertEquals(config.getOnError(), BotDetectionDecision.Action.CAPTCHA);
        assertFalse(config.isAllowOnVerifyError());
        assertEquals(config.getCorrelationHeader(), "X-Correlation-ID");
        assertFalse(config.isSendUsername());
        assertTrue(config.getProviderProperties().isEmpty());
    }

    @DataProvider
    public Object[][] disabledConfigurations() {

        return new Object[][]{
                {null, "http"},
                {"false", "http"},
                {"true", null},
                {"true", " "},
        };
    }

    @Test(dataProvider = "disabledConfigurations")
    public void testDisabled(String enabled, String provider) {

        Properties properties = new Properties();
        if (enabled != null) {
            properties.setProperty("bot.detection.enabled", enabled);
        }
        if (provider != null) {
            properties.setProperty("bot.detection.provider", provider);
        }

        BotDetectionConfig config = BotDetectionConfig.fromProperties(properties);

        assertFalse(config.isEnabled());
        assertNull(config.getProviderName());
    }

    @DataProvider
    public Object[][] actionValues() {

        return new Object[][]{
                {"allow", BotDetectionDecision.Action.ALLOW},
                {" ALLOW ", BotDetectionDecision.Action.ALLOW},
                {"captcha", BotDetectionDecision.Action.CAPTCHA},
                {"Block", BotDetectionDecision.Action.BLOCK},
                {"pending", BotDetectionDecision.Action.CAPTCHA},
                {"", BotDetectionDecision.Action.CAPTCHA},
                {null, BotDetectionDecision.Action.CAPTCHA},
        };
    }

    @Test(dataProvider = "actionValues")
    public void testActionParsing(String value, BotDetectionDecision.Action expected) {

        assertEquals(BotDetectionDecision.Action.fromValue(value), expected);
    }

    @Test
    public void testNullActionDefaultsToCaptcha() {

        assertEquals(new BotDetectionDecision(null, "ref").getAction(), BotDetectionDecision.Action.CAPTCHA);
    }
}
