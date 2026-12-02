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
import java.util.LinkedHashSet;
import java.util.Properties;

import static org.testng.Assert.assertEquals;
import static org.testng.Assert.assertFalse;
import static org.testng.Assert.assertTrue;

/**
 * Tests for {@link BotDetectionConfig} and {@link BotDetectionDecision}.
 */
public class BotDetectionConfigTest {

    @Test
    public void testFullConfiguration() {

        Properties properties = new Properties();
        properties.setProperty("bot.detection.enabled", "true");
        properties.setProperty("bot.detection.allowed_hosts", " Bot.Example.com, localhost ,,");
        properties.setProperty("bot.detection.max_timeout_ms", "2500");
        properties.setProperty("bot.detection.retry_count", "1");
        properties.setProperty("bot.detection.correlation_header", "X-Request-Id");

        BotDetectionConfig config = BotDetectionConfig.fromProperties(properties);

        assertTrue(config.isEnabled());
        assertEquals(config.getAllowedHosts(), new LinkedHashSet<>(Arrays.asList("bot.example.com", "localhost")));
        assertEquals(config.getMaxTimeoutMs(), 2500);
        assertEquals(config.getRetryCount(), 1);
        assertEquals(config.getCorrelationHeader(), "X-Request-Id");
    }

    @Test
    public void testDefaultsAndInvalidValues() {

        Properties properties = new Properties();
        properties.setProperty("bot.detection.enabled", "true");
        properties.setProperty("bot.detection.max_timeout_ms", "-5");
        properties.setProperty("bot.detection.retry_count", "lots");

        BotDetectionConfig config = BotDetectionConfig.fromProperties(properties);

        assertTrue(config.isEnabled());
        assertTrue(config.getAllowedHosts().isEmpty());
        assertEquals(config.getMaxTimeoutMs(), BotDetectionConfig.DEFAULT_MAX_TIMEOUT_MS);
        assertEquals(config.getRetryCount(), 0);
        assertEquals(config.getCorrelationHeader(), "X-Correlation-ID");
    }

    @Test
    public void testRetryCountIsCapped() {

        Properties properties = new Properties();
        properties.setProperty("bot.detection.enabled", "true");
        properties.setProperty("bot.detection.retry_count", "50");

        assertEquals(BotDetectionConfig.fromProperties(properties).getRetryCount(), 3);
    }

    @DataProvider
    public Object[][] disabledValues() {

        return new Object[][]{{null}, {""}, {"false"}, {"yes"}};
    }

    @Test(dataProvider = "disabledValues")
    public void testDisabled(String enabled) {

        Properties properties = new Properties();
        if (enabled != null) {
            properties.setProperty("bot.detection.enabled", enabled);
        }
        properties.setProperty("bot.detection.allowed_hosts", "bot.example.com");

        BotDetectionConfig config = BotDetectionConfig.fromProperties(properties);

        assertFalse(config.isEnabled());
        assertTrue(config.getAllowedHosts().isEmpty());
    }

    @DataProvider
    public Object[][] actions() {

        return new Object[][]{
                {"allow", BotDetectionDecision.Action.ALLOW},
                {" CAPTCHA ", BotDetectionDecision.Action.CAPTCHA},
                {"Block", BotDetectionDecision.Action.BLOCK},
                {"unknown", BotDetectionDecision.Action.CAPTCHA},
                {"", BotDetectionDecision.Action.CAPTCHA},
                {null, BotDetectionDecision.Action.CAPTCHA}
        };
    }

    @Test(dataProvider = "actions")
    public void testActionParsing(String value, BotDetectionDecision.Action expected) {

        assertEquals(BotDetectionDecision.Action.fromValue(value), expected);
    }

    @Test
    public void testNullActionDefaultsToCaptcha() {

        assertEquals(new BotDetectionDecision(null, "r").getAction(), BotDetectionDecision.Action.CAPTCHA);
    }
}
