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

package org.wso2.carbon.identity.captcha.function;

import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;
import org.graalvm.polyglot.HostAccess;
import org.wso2.carbon.identity.application.authentication.framework.config.model.SequenceConfig;
import org.wso2.carbon.identity.application.authentication.framework.config.model.StepConfig;
import org.wso2.carbon.identity.application.authentication.framework.config.model.graph.js.JsAuthenticationContext;
import org.wso2.carbon.identity.application.authentication.framework.context.AuthenticationContext;
import org.wso2.carbon.identity.captcha.util.CaptchaConstants;

/**
 * Sets {@link CaptchaConstants#LOGIN_CAPTCHA_SKIPPED_PROPERTY} on the authentication context.
 */
public class SkipLoginCaptchaFunctionImpl implements SkipLoginCaptchaFunction {

    private static final Log log = LogFactory.getLog(SkipLoginCaptchaFunctionImpl.class);

    @Override
    @HostAccess.Export
    public void skipLoginCaptcha(JsAuthenticationContext context) {

        if (context == null || context.getWrapped() == null) {
            return;
        }
        AuthenticationContext authContext = context.getWrapped();
        if (hasCompletedStep(authContext)) {
            log.warn("skipLoginCaptcha was called after a login step had run, so it has no effect on that step. " +
                    "Call it before the first executeStep in the script of application: " +
                    authContext.getServiceProviderName());
        }
        authContext.setProperty(CaptchaConstants.LOGIN_CAPTCHA_SKIPPED_PROPERTY, CaptchaConstants.TRUE);
        if (log.isDebugEnabled()) {
            log.debug("Login captcha turned off by the adaptive script of application: " +
                    authContext.getServiceProviderName());
        }
    }

    private static boolean hasCompletedStep(AuthenticationContext context) {

        SequenceConfig sequenceConfig = context.getSequenceConfig();
        if (sequenceConfig == null || sequenceConfig.getStepMap() == null) {
            return false;
        }
        for (StepConfig step : sequenceConfig.getStepMap().values()) {
            if (step != null && step.isCompleted()) {
                return true;
            }
        }
        return false;
    }
}
