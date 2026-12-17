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

/**
 * Answer to a bot challenge decision: what IS should do with the request, and the bot challenge service's reference
 * for it.
 */
public class BotDetectionDecision {

    /**
     * What IS should do with the request.
     */
    public enum Action {

        /** Render the page without a captcha. */
        ALLOW,
        /** Render the page with a captcha and verify the token on submit. */
        CAPTCHA,
        /** Don't render the page; show an access-denied page instead. */
        BLOCK;

        /**
         * Parse an action name case-insensitively. Unknown or blank values map to {@link #CAPTCHA}, so an
         * unexpected answer never lets a request through unchallenged.
         *
         * @param value Action name, for example "allow".
         * @return Parsed action.
         */
        public static Action fromValue(String value) {

            if (StringUtils.isBlank(value)) {
                return CAPTCHA;
            }
            for (Action action : values()) {
                if (action.name().equalsIgnoreCase(value.trim())) {
                    return action;
                }
            }
            return CAPTCHA;
        }
    }

    private final Action action;
    private final String reference;

    public BotDetectionDecision(Action action, String reference) {

        this.action = action == null ? Action.CAPTCHA : action;
        this.reference = reference;
    }

    public static BotDetectionDecision of(Action action) {

        return new BotDetectionDecision(action, null);
    }

    public Action getAction() {

        return action;
    }

    /**
     * The bot challenge service's reference for this decision, sent back with the token on verification.
     *
     * @return Reference, or null.
     */
    public String getReference() {

        return reference;
    }

    @Override
    public String toString() {

        return action + (reference == null ? "" : " (ref " + reference + ")");
    }
}
