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

import java.net.URI;
import java.net.URISyntaxException;
import java.util.Arrays;
import java.util.Collections;
import java.util.LinkedHashSet;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.stream.Collectors;

/**
 * An organization's Bot Challenge Service settings, resolved from the {@link BotChallengeServiceConnector}
 * properties and checked against the server's {@link BotDetectionConfig}.
 */
public class BotChallengeServiceSettings {

    /**
     * How IS authenticates to the service. The names match the Actions endpoint authentication types.
     */
    public enum AuthType {

        NONE, BASIC, BEARER, API_KEY;

        static AuthType fromValue(String value) {

            if (StringUtils.isBlank(value) || BotChallengeServiceConnector.NONE.equalsIgnoreCase(value.trim())) {
                return NONE;
            }
            for (AuthType type : values()) {
                if (type.name().equalsIgnoreCase(value.trim())) {
                    return type;
                }
            }
            return null;
        }
    }

    private static final Set<String> LOOPBACK_HOSTS =
            new LinkedHashSet<>(Arrays.asList("localhost", "127.0.0.1", "[::1]", "::1"));

    private final URI endpoint;
    private final AuthType authType;
    private final String authUsername;
    private final String authSecret;
    private final Set<String> allowedHeaders;
    private final int timeoutMs;
    private final int retryCount;
    private final boolean allowOnError;

    private BotChallengeServiceSettings(URI endpoint, AuthType authType, String authUsername, String authSecret,
                                        Set<String> allowedHeaders, int timeoutMs, int retryCount,
                                        boolean allowOnError) {

        this.endpoint = endpoint;
        this.authType = authType;
        this.authUsername = authUsername;
        this.authSecret = authSecret;
        this.allowedHeaders = allowedHeaders;
        this.timeoutMs = timeoutMs;
        this.retryCount = retryCount;
        this.allowOnError = allowOnError;
    }

    /**
     * Resolve an organization's settings.
     *
     * @param values       Connector property values for the organization.
     * @param serverConfig Server-wide configuration.
     * @return Settings, or null when the organization hasn't turned the service on.
     * @throws BotDetectionException If the service is on but its settings are unusable, for example an endpoint
     *                               that isn't HTTPS or isn't on an allowed host.
     */
    public static BotChallengeServiceSettings resolve(Map<String, String> values, BotDetectionConfig serverConfig)
            throws BotDetectionException {

        if (!serverConfig.isEnabled() || !Boolean.parseBoolean(get(values, BotChallengeServiceConnector.ENABLE))) {
            return null;
        }

        URI endpoint = parseEndpoint(get(values, BotChallengeServiceConnector.ENDPOINT_URI), serverConfig);
        AuthType authType = AuthType.fromValue(get(values, BotChallengeServiceConnector.AUTH_TYPE));
        if (authType == null) {
            throw new BotDetectionException("Unknown bot challenge service authentication type '" +
                    get(values, BotChallengeServiceConnector.AUTH_TYPE) + "'. Use NONE, BASIC, BEARER or API_KEY.");
        }
        String authUsername = get(values, BotChallengeServiceConnector.AUTH_USERNAME);
        String authSecret = get(values, BotChallengeServiceConnector.AUTH_SECRET);
        if ((authType == AuthType.BASIC || authType == AuthType.API_KEY) && authUsername == null) {
            throw new BotDetectionException("Bot challenge service authentication " + authType +
                    " needs a username or header name.");
        }
        if (authType != AuthType.NONE && authSecret == null) {
            throw new BotDetectionException("Bot challenge service authentication " + authType + " needs a secret.");
        }

        int timeoutMs = parseTimeout(get(values, BotChallengeServiceConnector.TIMEOUT_MS),
                serverConfig.getMaxTimeoutMs());
        return new BotChallengeServiceSettings(endpoint, authType, authUsername, authSecret,
                parseHeaders(get(values, BotChallengeServiceConnector.ALLOWED_HEADERS)), timeoutMs,
                parseRetryCount(get(values, BotChallengeServiceConnector.RETRY_COUNT)),
                Boolean.parseBoolean(get(values, BotChallengeServiceConnector.ALLOW_ON_ERROR)));
    }

    /**
     * An endpoint must be HTTPS on a host in {@code allowed_hosts}. Plain HTTP is accepted only for a loopback
     * host that is also allowed, for local testing.
     */
    static URI parseEndpoint(String value, BotDetectionConfig serverConfig) throws BotDetectionException {

        if (value == null) {
            throw new BotDetectionException("The bot challenge service is on but has no endpoint URL.");
        }
        URI uri;
        try {
            uri = new URI(value);
        } catch (URISyntaxException e) {
            throw new BotDetectionException("Invalid bot challenge service endpoint URL: " + value, e);
        }
        String scheme = uri.getScheme() == null ? "" : uri.getScheme().toLowerCase(Locale.ROOT);
        String host = uri.getHost() == null ? null : uri.getHost().toLowerCase(Locale.ROOT);
        if (host == null || !("https".equals(scheme) || ("http".equals(scheme) && LOOPBACK_HOSTS.contains(host)))) {
            throw new BotDetectionException("Bot challenge service endpoint must use HTTPS (plain HTTP only for " +
                    "localhost): " + value);
        }
        if (!serverConfig.getAllowedHosts().contains(host)) {
            throw new BotDetectionException("Bot challenge service host '" + host + "' isn't in [bot_detection] " +
                    "allowed_hosts.");
        }
        return uri;
    }

    private static int parseTimeout(String value, int maxTimeoutMs) {

        int timeout = Integer.parseInt(BotChallengeServiceConnector.DEFAULT_TIMEOUT_MS);
        if (value != null) {
            try {
                int parsed = Integer.parseInt(value);
                if (parsed > 0) {
                    timeout = parsed;
                }
            } catch (NumberFormatException e) {
                // Keep the default.
            }
        }
        return Math.min(timeout, maxTimeoutMs);
    }

    /**
     * @return The retry count, 0 when it is missing or invalid, and at most
     * {@value BotChallengeServiceConnector#MAX_RETRY_COUNT}.
     */
    private static int parseRetryCount(String value) {

        if (value == null) {
            return 0;
        }
        try {
            return Math.min(BotChallengeServiceConnector.MAX_RETRY_COUNT, Math.max(0, Integer.parseInt(value)));
        } catch (NumberFormatException e) {
            return 0;
        }
    }

    private static Set<String> parseHeaders(String value) {

        if (value == null) {
            return Collections.emptySet();
        }
        Set<String> headers = Arrays.stream(value.split(","))
                .map(String::trim)
                .filter(StringUtils::isNotEmpty)
                .map(header -> header.toLowerCase(Locale.ROOT))
                .collect(Collectors.toCollection(LinkedHashSet::new));
        return Collections.unmodifiableSet(headers);
    }

    /**
     * @return The trimmed value, or null when it is blank or the {@value BotChallengeServiceConnector#NONE}
     * placeholder.
     */
    private static String get(Map<String, String> values, String name) {

        String value = values == null ? null : StringUtils.trimToNull(values.get(name));
        return value == null || BotChallengeServiceConnector.NONE.equalsIgnoreCase(value) ? null : value;
    }

    public URI getEndpoint() {

        return endpoint;
    }

    public AuthType getAuthType() {

        return authType;
    }

    public String getAuthUsername() {

        return authUsername;
    }

    public String getAuthSecret() {

        return authSecret;
    }

    /**
     * @return Lower-case names of the request headers to forward.
     */
    public Set<String> getAllowedHeaders() {

        return allowedHeaders;
    }

    public int getTimeoutMs() {

        return timeoutMs;
    }

    /**
     * @return True if a failed decision lets the user through; false (default) shows the captcha. A failed token
     * check always rejects the submit.
     */
    /**
     * @return Extra attempts after a connection failure, a timeout or an HTTP 5xx.
     */
    public int getRetryCount() {

        return retryCount;
    }

    public boolean isAllowOnError() {

        return allowOnError;
    }

    @Override
    public String toString() {

        return "endpoint=" + endpoint + ", auth=" + authType + ", timeoutMs=" + timeoutMs + ", retries=" + retryCount;
    }
}
