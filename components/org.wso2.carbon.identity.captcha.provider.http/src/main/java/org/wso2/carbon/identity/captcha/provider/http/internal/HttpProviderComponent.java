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

package org.wso2.carbon.identity.captcha.provider.http.internal;

import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;
import org.osgi.framework.ServiceRegistration;
import org.osgi.service.component.ComponentContext;
import org.osgi.service.component.annotations.Activate;
import org.osgi.service.component.annotations.Component;
import org.osgi.service.component.annotations.Deactivate;
import org.wso2.carbon.identity.captcha.botdetection.BotDetectionDecisionProvider;
import org.wso2.carbon.identity.captcha.provider.http.HttpBotDetectionDecisionProvider;

/**
 * Registers the HTTP bot detection decision provider.
 */
@Component(
        name = "org.wso2.carbon.identity.captcha.provider.http.internal.HttpProviderComponent",
        immediate = true)
public class HttpProviderComponent {

    private static final Log log = LogFactory.getLog(HttpProviderComponent.class);

    private HttpBotDetectionDecisionProvider provider;
    private ServiceRegistration<BotDetectionDecisionProvider> registration;

    @Activate
    protected void activate(ComponentContext context) {

        provider = new HttpBotDetectionDecisionProvider();
        registration = context.getBundleContext().registerService(BotDetectionDecisionProvider.class, provider, null);
        if (log.isDebugEnabled()) {
            log.debug("HTTP bot detection decision provider registered.");
        }
    }

    @Deactivate
    protected void deactivate(ComponentContext context) {

        if (registration != null) {
            registration.unregister();
            registration = null;
        }
        if (provider != null) {
            provider.close();
            provider = null;
        }
    }
}
