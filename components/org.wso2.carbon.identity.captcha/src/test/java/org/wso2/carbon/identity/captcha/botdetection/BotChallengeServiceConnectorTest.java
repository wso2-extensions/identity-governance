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

import org.testng.annotations.Test;
import org.wso2.carbon.identity.application.common.model.Property;

import java.util.Arrays;
import java.util.Collections;
import java.util.Map;
import java.util.Properties;

import static org.testng.Assert.assertEquals;
import static org.testng.Assert.assertFalse;
import static org.testng.Assert.assertTrue;

/**
 * Tests for {@link BotChallengeServiceConnector}.
 */
public class BotChallengeServiceConnectorTest {

    private final BotChallengeServiceConnector connector = new BotChallengeServiceConnector();

    @Test
    public void testIdentity() {

        assertEquals(connector.getName(), "bot-challenge-service");
        assertEquals(connector.getFriendlyName(), "Bot Challenge Service");
        assertEquals(connector.getCategory(), "Login Attempts Security");
        // Property names must not start with the connector name, or the Console loses their order.
        for (String name : connector.getPropertyNames()) {
            assertFalse(name.startsWith(connector.getName()), name);
        }
    }

    @Test
    public void testEveryPropertyIsDescribedAndDefaulted() throws Exception {

        Properties defaults = connector.getDefaultPropertyValues("carbon.super");
        Map<String, String> names = connector.getPropertyNameMapping();
        Map<String, String> descriptions = connector.getPropertyDescriptionMapping();
        Map<String, Property> meta = connector.getMetaData();
        for (String name : connector.getPropertyNames()) {
            assertTrue(defaults.containsKey(name), name);
            assertTrue(names.containsKey(name), name);
            assertTrue(descriptions.containsKey(name), name);
            assertTrue(meta.containsKey(name), name);
        }
        assertEquals(defaults.getProperty(BotChallengeServiceConnector.ENABLE), "false");
        assertEquals(defaults.getProperty(BotChallengeServiceConnector.ENDPOINT_URI), "none");
        assertEquals(defaults.getProperty(BotChallengeServiceConnector.TIMEOUT_MS), "1000");
        assertEquals(defaults.getProperty(BotChallengeServiceConnector.RETRY_COUNT), "0");
    }

    @Test
    public void testSelectedDefaults() throws Exception {

        Map<String, String> values = connector.getDefaultPropertyValues(
                new String[]{BotChallengeServiceConnector.AUTH_TYPE, "unknown"}, "carbon.super");

        assertEquals(values, Collections.singletonMap(BotChallengeServiceConnector.AUTH_TYPE, "NONE"));
    }

    @Test
    public void testSecretIsConfidential() {

        assertEquals(connector.getConfidentialPropertyValues("carbon.super"),
                Collections.singletonList(BotChallengeServiceConnector.AUTH_SECRET));
        assertTrue(BotChallengeServiceConnector.AUTH_SECRET.startsWith("__secret__"));
        assertTrue(connector.getMetaData().get(BotChallengeServiceConnector.AUTH_SECRET).isConfidential());
        assertEquals(Arrays.asList(connector.getMetaData().get(BotChallengeServiceConnector.AUTH_TYPE).getOptions()),
                Arrays.asList("NONE", "BASIC", "BEARER", "API_KEY"));
    }
}
