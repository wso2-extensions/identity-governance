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

import org.testng.annotations.Test;
import org.wso2.carbon.identity.application.authentication.framework.config.model.SequenceConfig;
import org.wso2.carbon.identity.application.authentication.framework.config.model.StepConfig;
import org.wso2.carbon.identity.application.authentication.framework.config.model.graph.js.JsAuthenticationContext;
import org.wso2.carbon.identity.application.authentication.framework.context.AuthenticationContext;
import org.wso2.carbon.identity.captcha.util.CaptchaConstants;
import org.wso2.carbon.identity.captcha.util.CaptchaUtil;

import java.util.HashMap;
import java.util.Map;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.testng.Assert.assertEquals;
import static org.testng.Assert.assertFalse;
import static org.testng.Assert.assertTrue;

/**
 * Tests for {@link SkipLoginCaptchaFunctionImpl}.
 */
public class SkipLoginCaptchaFunctionImplTest {

    @Test
    public void testSkipBeforeFirstStepMarksContext() {

        AuthenticationContext context = new AuthenticationContext();
        assertFalse(CaptchaUtil.isLoginCaptchaSkipped(context));

        new SkipLoginCaptchaFunctionImpl().skipLoginCaptcha(wrap(context));

        assertEquals(context.getProperty(CaptchaConstants.LOGIN_CAPTCHA_SKIPPED_PROPERTY), CaptchaConstants.TRUE);
        assertTrue(CaptchaUtil.isLoginCaptchaSkipped(context));
    }

    @Test
    public void testSkipAfterCompletedStepStillMarksContext() {

        AuthenticationContext context = new AuthenticationContext();
        StepConfig step = new StepConfig();
        step.setCompleted(true);
        Map<Integer, StepConfig> steps = new HashMap<>();
        steps.put(1, step);
        SequenceConfig sequenceConfig = new SequenceConfig();
        sequenceConfig.setStepMap(steps);
        context.setSequenceConfig(sequenceConfig);

        new SkipLoginCaptchaFunctionImpl().skipLoginCaptcha(wrap(context));

        assertTrue(CaptchaUtil.isLoginCaptchaSkipped(context));
    }

    @Test
    public void testNullContextIsIgnored() {

        new SkipLoginCaptchaFunctionImpl().skipLoginCaptcha(null);
        assertFalse(CaptchaUtil.isLoginCaptchaSkipped((AuthenticationContext) null));
    }

    private static JsAuthenticationContext wrap(AuthenticationContext context) {

        JsAuthenticationContext jsContext = mock(JsAuthenticationContext.class);
        when(jsContext.getWrapped()).thenReturn(context);
        return jsContext;
    }
}
