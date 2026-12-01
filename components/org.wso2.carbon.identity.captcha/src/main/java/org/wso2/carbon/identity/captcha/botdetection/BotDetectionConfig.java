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

import org.apache.commons.lang.StringUtils;

import java.util.Collections;
import java.util.HashMap;
import java.util.Map;
import java.util.Properties;

/**
 * Server-wide bot detection settings, read from captcha-config.properties, which deployment.toml's
 * {@code [bot_detection]} table renders to:
 * <pre>
 * bot.detection.enabled=true
 * bot.detection.provider=http
 * bot.detection.on_error=captcha
 * bot.detection.on_verify_error=block
 * bot.detection.correlation_header=X-Correlation-ID
 * bot.detection.send_username=false
 * bot.detection.http.url=...        (provider properties, passed to the provider without the prefix)
 * </pre>
 */
public class BotDetectionConfig {

    static final String PREFIX = "bot.detection.";
    static final String ENABLED = PREFIX + "enabled";
    static final String PROVIDER = PREFIX + "provider";
    static final String ON_ERROR = PREFIX + "on_error";
    static final String ON_VERIFY_ERROR = PREFIX + "on_verify_error";
    static final String CORRELATION_HEADER = PREFIX + "correlation_header";
    static final String SEND_USERNAME = PREFIX + "send_username";

    private static final String DEFAULT_CORRELATION_HEADER = "X-Correlation-ID";

    private final boolean enabled;
    private final String providerName;
    private final BotDetectionDecision.Action onError;
    private final boolean allowOnVerifyError;
    private final String correlationHeader;
    private final boolean sendUsername;
    private final Map<String, String> providerProperties;

    private BotDetectionConfig(boolean enabled, String providerName, BotDetectionDecision.Action onError,
                               boolean allowOnVerifyError, String correlationHeader, boolean sendUsername,
                               Map<String, String> providerProperties) {

        this.enabled = enabled;
        this.providerName = providerName;
        this.onError = onError;
        this.allowOnVerifyError = allowOnVerifyError;
        this.correlationHeader = correlationHeader;
        this.sendUsername = sendUsername;
        this.providerProperties = providerProperties;
    }

    /**
     * Bot detection is off: every hook point keeps today's rule.
     *
     * @return Disabled configuration.
     */
    public static BotDetectionConfig disabled() {

        return new BotDetectionConfig(false, null, BotDetectionDecision.Action.CAPTCHA, false,
                DEFAULT_CORRELATION_HEADER, false, Collections.emptyMap());
    }

    /**
     * Build the configuration from the loaded (and secret-resolved) captcha properties.
     *
     * @param properties Captcha properties.
     * @return Configuration.
     */
    public static BotDetectionConfig fromProperties(Properties properties) {

        String providerName = StringUtils.trimToNull(properties.getProperty(PROVIDER));
        boolean enabled = Boolean.parseBoolean(StringUtils.trim(properties.getProperty(ENABLED)))
                && providerName != null;
        if (!enabled) {
            return disabled();
        }

        // Only "allow", "captcha" and "block" are accepted; anything else falls back to captcha.
        BotDetectionDecision.Action onError =
                BotDetectionDecision.Action.fromValue(properties.getProperty(ON_ERROR));
        // Only "allow" lets a submit through when verification fails; anything else rejects it.
        boolean allowOnVerifyError = "allow".equalsIgnoreCase(StringUtils.trim(properties.getProperty(ON_VERIFY_ERROR)));
        String correlationHeader = StringUtils.defaultIfBlank(
                StringUtils.trim(properties.getProperty(CORRELATION_HEADER)), DEFAULT_CORRELATION_HEADER);
        boolean sendUsername = Boolean.parseBoolean(StringUtils.trim(properties.getProperty(SEND_USERNAME)));

        String providerPrefix = PREFIX + providerName + ".";
        Map<String, String> providerProperties = new HashMap<>();
        for (String key : properties.stringPropertyNames()) {
            if (key.startsWith(providerPrefix)) {
                providerProperties.put(key.substring(providerPrefix.length()),
                        StringUtils.trim(properties.getProperty(key)));
            }
        }
        return new BotDetectionConfig(true, providerName, onError, allowOnVerifyError, correlationHeader, sendUsername,
                Collections.unmodifiableMap(providerProperties));
    }

    public boolean isEnabled() {

        return enabled;
    }

    public String getProviderName() {

        return providerName;
    }

    public BotDetectionDecision.Action getOnError() {

        return onError;
    }

    /**
     * @return True if a submit is let through when the provider's verification fails; false (default) rejects it.
     */
    public boolean isAllowOnVerifyError() {

        return allowOnVerifyError;
    }

    public String getCorrelationHeader() {

        return correlationHeader;
    }

    public boolean isSendUsername() {

        return sendUsername;
    }

    public Map<String, String> getProviderProperties() {

        return providerProperties;
    }
}
