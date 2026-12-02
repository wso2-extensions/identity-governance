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

import org.wso2.carbon.identity.application.common.model.Property;
import org.wso2.carbon.identity.governance.IdentityGovernanceException;
import org.wso2.carbon.identity.governance.IdentityMgtConstants;
import org.wso2.carbon.identity.governance.common.IdentityConnectorConfig;

import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;

/**
 * Governance connector holding an organization's Bot Challenge Service settings: the external service IS asks
 * whether a protected page needs a captcha, and which verifies the captcha token. Registered only when
 * {@code [bot_detection] enabled = true}. The Console shows it as a section of the Bot Detection page.
 * <p>
 * Text properties default to {@value #NONE} rather than empty, because the Console's generic connector form
 * requires every text field; {@value #NONE} is read as "not set".
 */
public class BotChallengeServiceConnector implements IdentityConnectorConfig {

    public static final String CONNECTOR_NAME = "bot-challenge-service";
    public static final String NONE = "none";

    public static final String ENABLE = "botChallenge.enable";
    public static final String ENDPOINT_URI = "botChallenge.endpoint.uri";
    public static final String AUTH_TYPE = "botChallenge.endpoint.authType";
    public static final String AUTH_USERNAME = "botChallenge.endpoint.authUsername";
    public static final String AUTH_SECRET = "__secret__botChallenge.endpoint.authSecret";
    public static final String ALLOWED_HEADERS = "botChallenge.endpoint.allowedHeaders";
    public static final String TIMEOUT_MS = "botChallenge.timeoutMs";
    public static final String SEND_USERNAME = "botChallenge.sendUsername";
    public static final String ALLOW_ON_ERROR = "botChallenge.allowOnError";
    public static final String ALLOW_ON_VERIFY_ERROR = "botChallenge.allowOnVerifyError";

    static final String DEFAULT_TIMEOUT_MS = "1000";

    private static final String[] PROPERTY_NAMES = {ENABLE, ENDPOINT_URI, AUTH_TYPE, AUTH_USERNAME, AUTH_SECRET,
            ALLOWED_HEADERS, TIMEOUT_MS, SEND_USERNAME, ALLOW_ON_ERROR, ALLOW_ON_VERIFY_ERROR};

    @Override
    public String getName() {

        return CONNECTOR_NAME;
    }

    @Override
    public String getFriendlyName() {

        return "Bot Challenge Service";
    }

    @Override
    public String getCategory() {

        return "Login Attempts Security";
    }

    @Override
    public String getSubCategory() {

        return "DEFAULT";
    }

    @Override
    public int getOrder() {

        return 1;
    }

    @Override
    public Map<String, String> getPropertyNameMapping() {

        Map<String, String> names = new LinkedHashMap<>();
        names.put(ENABLE, "Use a bot challenge service");
        names.put(ENDPOINT_URI, "Endpoint URL");
        names.put(AUTH_TYPE, "Authentication type");
        names.put(AUTH_USERNAME, "Username or API key header");
        names.put(AUTH_SECRET, "Password, token or API key");
        names.put(ALLOWED_HEADERS, "Forwarded request headers");
        names.put(TIMEOUT_MS, "Timeout (ms)");
        names.put(SEND_USERNAME, "Send the username");
        names.put(ALLOW_ON_ERROR, "Allow when a decision fails");
        names.put(ALLOW_ON_VERIFY_ERROR, "Allow when a token check fails");
        return names;
    }

    @Override
    public Map<String, String> getPropertyDescriptionMapping() {

        Map<String, String> descriptions = new LinkedHashMap<>();
        descriptions.put(ENABLE, "Ask the bot challenge service whether a protected page needs a captcha, and send " +
                "it the captcha token to verify.");
        descriptions.put(ENDPOINT_URI, "HTTPS URL of the bot challenge service. Its host must be in the server's " +
                "[bot_detection] allowed_hosts.");
        descriptions.put(AUTH_TYPE, "NONE, BASIC, BEARER or API_KEY.");
        descriptions.put(AUTH_USERNAME, "The username for BASIC, or the header name for API_KEY.");
        descriptions.put(AUTH_SECRET, "The password for BASIC, the token for BEARER, or the key for API_KEY.");
        descriptions.put(ALLOWED_HEADERS, "Comma-separated request headers to forward, such as x-correlation-id.");
        descriptions.put(TIMEOUT_MS, "Timeout for each call, capped by the server's [bot_detection] max_timeout_ms.");
        descriptions.put(SEND_USERNAME, "Include the username when it is already known.");
        descriptions.put(ALLOW_ON_ERROR, "When a decision can't be obtained, let the user through instead of " +
                "showing the captcha.");
        descriptions.put(ALLOW_ON_VERIFY_ERROR, "When a token can't be checked, accept the submit instead of " +
                "rejecting it.");
        return descriptions;
    }

    @Override
    public String[] getPropertyNames() {

        return PROPERTY_NAMES.clone();
    }

    @Override
    public Properties getDefaultPropertyValues(String tenantDomain) throws IdentityGovernanceException {

        Properties properties = new Properties();
        properties.putAll(getDefaults());
        return properties;
    }

    @Override
    public Map<String, String> getDefaultPropertyValues(String[] propertyNames, String tenantDomain)
            throws IdentityGovernanceException {

        Map<String, String> defaults = getDefaults();
        Map<String, String> values = new HashMap<>();
        if (propertyNames != null) {
            for (String name : propertyNames) {
                if (defaults.containsKey(name)) {
                    values.put(name, defaults.get(name));
                }
            }
        }
        return values;
    }

    @Override
    public List<String> getConfidentialPropertyValues(String tenantDomain) {

        return Collections.singletonList(AUTH_SECRET);
    }

    @Override
    public Map<String, Property> getMetaData() {

        Map<String, Property> meta = new HashMap<>();
        String bool = IdentityMgtConstants.DataTypes.BOOLEAN.getValue();
        String string = IdentityMgtConstants.DataTypes.STRING.getValue();
        meta.put(ENABLE, typed(bool));
        meta.put(ENDPOINT_URI, typed(IdentityMgtConstants.DataTypes.URI.getValue()));
        Property authType = typed(string);
        authType.setOptions(new String[]{"NONE", "BASIC", "BEARER", "API_KEY"});
        meta.put(AUTH_TYPE, authType);
        meta.put(AUTH_USERNAME, typed(string));
        Property secret = typed(string);
        secret.setConfidential(true);
        meta.put(AUTH_SECRET, secret);
        meta.put(ALLOWED_HEADERS, typed(string));
        meta.put(TIMEOUT_MS, typed(IdentityMgtConstants.DataTypes.INTEGER.getValue()));
        meta.put(SEND_USERNAME, typed(bool));
        meta.put(ALLOW_ON_ERROR, typed(bool));
        meta.put(ALLOW_ON_VERIFY_ERROR, typed(bool));
        return meta;
    }

    static Map<String, String> getDefaults() {

        Map<String, String> defaults = new HashMap<>();
        defaults.put(ENABLE, "false");
        defaults.put(ENDPOINT_URI, NONE);
        defaults.put(AUTH_TYPE, BotChallengeServiceSettings.AuthType.NONE.name());
        defaults.put(AUTH_USERNAME, NONE);
        defaults.put(AUTH_SECRET, NONE);
        defaults.put(ALLOWED_HEADERS, NONE);
        defaults.put(TIMEOUT_MS, DEFAULT_TIMEOUT_MS);
        defaults.put(SEND_USERNAME, "false");
        defaults.put(ALLOW_ON_ERROR, "false");
        defaults.put(ALLOW_ON_VERIFY_ERROR, "false");
        return defaults;
    }

    private static Property typed(String type) {

        Property property = new Property();
        property.setType(type);
        return property;
    }
}
