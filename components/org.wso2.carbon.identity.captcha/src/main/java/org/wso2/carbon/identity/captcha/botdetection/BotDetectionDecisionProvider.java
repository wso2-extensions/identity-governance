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

import java.util.Map;

/**
 * Extension point for external bot detection services.
 * <p>
 * A provider decides, before IS renders a protected login, registration or recovery page, whether the request
 * needs a captcha. IS still renders the captcha and verifies its token itself; the provider only decides.
 * Providers register as OSGi services and are selected by name with {@code [bot_detection] provider} in
 * deployment.toml.
 */
public interface BotDetectionDecisionProvider {

    /**
     * Name used in deployment.toml to select this provider, for example "http".
     *
     * @return Provider name.
     */
    String getName();

    /**
     * Initialise the provider with its configuration: the keys under {@code [bot_detection.<name>]} in
     * deployment.toml, without the prefix. Called once, before the first {@link #decide} call.
     *
     * @param properties Provider properties, with secure vault values already resolved.
     */
    default void init(Map<String, String> properties) {

    }

    /**
     * Decide whether the request needs a captcha. Called at most once per login session or flow.
     *
     * @param request Details of the request IS is about to answer with a protected page.
     * @return Decision. Returning null counts as a failure and the configured failure policy applies.
     * @throws BotDetectionException If the decision service can't be reached or returns an error.
     */
    BotDetectionDecision decide(BotDetectionRequest request) throws BotDetectionException;

    /**
     * Verify the captcha token the user submitted on a page that showed a captcha. The request carries the token
     * ({@link BotDetectionRequest#getCaptchaToken()}) and the reference returned by {@link #decide}.
     * <p>
     * Returning null means this provider doesn't verify tokens, and IS verifies the token with Google itself.
     *
     * @param request Details of the submit request, with the captcha token.
     * @return {@link BotDetectionDecision.Action#ALLOW} if the token is valid, {@link BotDetectionDecision.Action#BLOCK}
     * if not, or null to leave verification to IS.
     * @throws BotDetectionException If the verification service can't be reached or returns an error. The submit is
     *                               then rejected, unless {@code on_verify_error} is "allow".
     */
    default BotDetectionDecision verify(BotDetectionRequest request) throws BotDetectionException {

        return null;
    }

    /**
     * Check a captcha token on its own, in place of IS's own Google check. Used by every path that checks a token
     * without having asked for a decision first: JSP recovery and self sign-up, resend confirmation,
     * identifier-first and OTP-first sign-in, the recovery REST API, and the sign-in and flow hooks when the
     * provider doesn't {@link #verify}. The request carries the client details and
     * {@link BotDetectionRequest#getCaptchaToken()}, but no session or reference.
     *
     * @param request Client details and the captcha token.
     * @return TRUE if the token is valid, FALSE if not, or null to leave the check to IS, which then asks Google.
     * @throws BotDetectionException If the service can't be reached or returns an error. The token is then
     *                               rejected, unless {@code on_verify_error} is "allow".
     */
    default Boolean validateToken(BotDetectionRequest request) throws BotDetectionException {

        return null;
    }
}
