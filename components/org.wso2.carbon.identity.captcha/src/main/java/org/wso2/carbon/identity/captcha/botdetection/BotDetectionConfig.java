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
import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;

import java.util.Arrays;
import java.util.Collections;
import java.util.LinkedHashSet;
import java.util.Locale;
import java.util.Properties;
import java.util.Set;
import java.util.stream.Collectors;

/**
 * Server-wide bot detection settings, read from captcha-config.properties, which deployment.toml's
 * {@code [bot_detection]} table renders to:
 * <pre>
 * bot.detection.enabled=true                      registers the Bot Challenge Service connector
 * bot.detection.allowed_hosts=bot.example.com     hosts an organization's endpoint may use (comma-separated)
 * bot.detection.max_timeout_ms=3000               cap on an organization's timeout
 * bot.detection.retry_count=0                     retries after a connection failure or an HTTP 5xx
 * bot.detection.correlation_header=X-Correlation-ID
 * </pre>
 * Each organization configures its endpoint in the Bot Challenge Service connector.
 */
public class BotDetectionConfig {

    private static final Log log = LogFactory.getLog(BotDetectionConfig.class);

    static final String PREFIX = "bot.detection.";
    static final String ENABLED = PREFIX + "enabled";
    static final String ALLOWED_HOSTS = PREFIX + "allowed_hosts";
    static final String MAX_TIMEOUT_MS = PREFIX + "max_timeout_ms";
    static final String RETRY_COUNT = PREFIX + "retry_count";
    static final String CORRELATION_HEADER = PREFIX + "correlation_header";

    static final int DEFAULT_MAX_TIMEOUT_MS = 3000;
    private static final int MAX_RETRY_COUNT = 3;
    private static final String DEFAULT_CORRELATION_HEADER = "X-Correlation-ID";

    private final boolean enabled;
    private final Set<String> allowedHosts;
    private final int maxTimeoutMs;
    private final int retryCount;
    private final String correlationHeader;

    private BotDetectionConfig(boolean enabled, Set<String> allowedHosts, int maxTimeoutMs, int retryCount,
                               String correlationHeader) {

        this.enabled = enabled;
        this.allowedHosts = allowedHosts;
        this.maxTimeoutMs = maxTimeoutMs;
        this.retryCount = retryCount;
        this.correlationHeader = correlationHeader;
    }

    /**
     * Bot detection is off: every hook point keeps today's rule.
     *
     * @return Disabled configuration.
     */
    public static BotDetectionConfig disabled() {

        return new BotDetectionConfig(false, Collections.emptySet(), DEFAULT_MAX_TIMEOUT_MS, 0,
                DEFAULT_CORRELATION_HEADER);
    }

    /**
     * Build the configuration from the loaded captcha properties.
     *
     * @param properties Captcha properties.
     * @return Configuration.
     */
    public static BotDetectionConfig fromProperties(Properties properties) {

        if (!Boolean.parseBoolean(StringUtils.trim(properties.getProperty(ENABLED)))) {
            return disabled();
        }
        Set<String> allowedHosts = parseHosts(properties.getProperty(ALLOWED_HOSTS));
        if (allowedHosts.isEmpty()) {
            log.warn("[bot_detection] allowed_hosts is empty, so no organization can use a bot challenge service. " +
                    "Add the hosts of the services organizations may call.");
        }
        int maxTimeoutMs = parsePositive(properties.getProperty(MAX_TIMEOUT_MS), DEFAULT_MAX_TIMEOUT_MS,
                "max_timeout_ms");
        int retryCount = Math.min(MAX_RETRY_COUNT, parseNonNegative(properties.getProperty(RETRY_COUNT)));
        String correlationHeader = StringUtils.defaultIfBlank(
                StringUtils.trim(properties.getProperty(CORRELATION_HEADER)), DEFAULT_CORRELATION_HEADER);
        return new BotDetectionConfig(true, Collections.unmodifiableSet(allowedHosts), maxTimeoutMs, retryCount,
                correlationHeader);
    }

    /**
     * @return True if the server allows bot detection. Each organization still has to turn on its Bot Challenge
     * Service; until then its hook points keep today's rule.
     */
    public boolean isEnabled() {

        return enabled;
    }

    /**
     * @return Lower-case host names an organization's endpoint may point at.
     */
    public Set<String> getAllowedHosts() {

        return allowedHosts;
    }

    public int getMaxTimeoutMs() {

        return maxTimeoutMs;
    }

    public int getRetryCount() {

        return retryCount;
    }

    public String getCorrelationHeader() {

        return correlationHeader;
    }

    private static Set<String> parseHosts(String value) {

        if (StringUtils.isBlank(value)) {
            return new LinkedHashSet<>();
        }
        return Arrays.stream(value.split(","))
                .map(String::trim)
                .filter(StringUtils::isNotEmpty)
                .map(host -> host.toLowerCase(Locale.ROOT))
                .collect(Collectors.toCollection(LinkedHashSet::new));
    }

    private static int parsePositive(String value, int defaultValue, String name) {

        if (StringUtils.isBlank(value)) {
            return defaultValue;
        }
        try {
            int parsed = Integer.parseInt(value.trim());
            if (parsed > 0) {
                return parsed;
            }
        } catch (NumberFormatException e) {
            // Falls through to the warning.
        }
        log.warn("Invalid [bot_detection] " + name + " '" + value + "'. Using " + defaultValue + ".");
        return defaultValue;
    }

    private static int parseNonNegative(String value) {

        if (StringUtils.isBlank(value)) {
            return 0;
        }
        try {
            return Math.max(0, Integer.parseInt(value.trim()));
        } catch (NumberFormatException e) {
            log.warn("Invalid [bot_detection] retry_count '" + value + "'. Using 0.");
            return 0;
        }
    }
}
