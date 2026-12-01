/*
 * Copyright (c) 2025, WSO2 LLC. (http://www.wso2.com).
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

package org.wso2.carbon.identity.captcha.listener;

import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;
import org.wso2.carbon.identity.captcha.botdetection.BotDetectionDecision;
import org.wso2.carbon.identity.captcha.botdetection.BotDetectionRequest;
import org.wso2.carbon.identity.captcha.botdetection.BotDetectionService;
import org.wso2.carbon.identity.captcha.exception.CaptchaClientException;
import org.wso2.carbon.identity.captcha.exception.CaptchaException;
import org.wso2.carbon.identity.captcha.util.CaptchaUtil;
import org.wso2.carbon.identity.flow.execution.engine.Constants;
import org.wso2.carbon.identity.flow.execution.engine.exception.FlowEngineClientException;
import org.wso2.carbon.identity.flow.execution.engine.exception.FlowEngineException;
import org.wso2.carbon.identity.flow.execution.engine.exception.FlowEngineServerException;
import org.wso2.carbon.identity.flow.execution.engine.listener.AbstractFlowExecutionListener;
import org.wso2.carbon.identity.flow.execution.engine.model.FlowExecutionContext;
import org.wso2.carbon.identity.flow.execution.engine.model.FlowExecutionStep;
import org.wso2.carbon.identity.flow.mgt.Constants.FlowTypes;
import org.wso2.carbon.identity.flow.mgt.model.ComponentDTO;

import java.util.Iterator;
import java.util.List;
import java.util.Map;

/**
 * Listener to handle captcha validation.
 */
public class CaptchaFlowExecutionListener extends AbstractFlowExecutionListener {

    private static final Log log = LogFactory.getLog(CaptchaFlowExecutionListener.class);

    public static final String CAPTCHA_ENABLED = "captchaEnabled";
    public static final String CAPTCHA_RESPONSE = "captchaResponse";
    public static final String CAPTCHA_KEY = "captchaKey";
    public static final String CAPTCHA_URL = "captchaURL";
    public static final String RECAPTCHA_TYPE = "recaptchaType";
    private static final String CAPTCHA_GOVERNANCE_CONFIG_KEY = "sso.login.recaptcha.enable";
    private static final String SELF_REGISTRATION_CAPTCHA_GOVERNANCE_CONFIG_KEY = "SelfRegistration.ReCaptcha";
    private static final String PASSWORD_RECOVERY_CAPTCHA_GOVERNANCE_CONFIG_KEY = "Recovery.ReCaptcha.Password.Enable";
    // Returned when bot detection blocks a flow. Outside the flow engine's own 60xxx range on purpose.
    static final String BOT_DETECTION_BLOCKED_ERROR_CODE = "BD-60001";
    // i18n keys: the accounts app shows a {{key}} message from a server-side extension through its own bundle.
    private static final String BOT_DETECTION_BLOCKED_MESSAGE = "{{bot.detection.blocked.message}}";
    private static final String BOT_DETECTION_BLOCKED_DESCRIPTION = "{{bot.detection.blocked.description}}";

    @Override
    public int getDefaultOrderId() {

        return 3;
    }

    @Override
    public int getExecutionOrderId() {

        return 3;
    }

    @Override
    public boolean isEnabled() {

        return true;
    }

    @Override
    public boolean doPreExecute(FlowExecutionContext flowExecutionContext) throws FlowEngineException {

        if (isReCaptchaDisabled(flowExecutionContext)) {
            return true;
        }

        if (BotDetectionService.getInstance().isEnabled() && getStoredDecision(flowExecutionContext) ==
                BotDetectionDecision.Action.BLOCK) {
            throw getBlockedException(flowExecutionContext);
        }

        validateCaptcha(flowExecutionContext);
        return true;
    }

    @Override
    public boolean doPostExecute(FlowExecutionStep step, FlowExecutionContext flowExecutionContext)
            throws FlowEngineException {

        if (isReCaptchaDisabled(flowExecutionContext)) {
            return true;
        }
        if (BotDetectionService.getInstance().isEnabled()) {
            applyBotDetection(step, flowExecutionContext);
            return true;
        }
        addCaptchaKeys(step, flowExecutionContext);
        return true;
    }

    /**
     * Bot detection decides whether the next page keeps its CAPTCHA component. Asks once per flow, and only when
     * the page has one.
     */
    private void applyBotDetection(FlowExecutionStep step, FlowExecutionContext context) throws FlowEngineException {

        if (step == null || step.getData() == null || !hasCaptchaComponent(step.getData().getComponents())) {
            return;
        }

        if (Boolean.parseBoolean(String.valueOf(context.getProperty(BotDetectionService.CAPTCHA_PASSED_PROPERTY)))) {
            removeCaptchaComponents(step.getData().getComponents());
            return;
        }

        BotDetectionDecision.Action action = getStoredDecision(context);
        if (action == null) {
            BotDetectionService service = BotDetectionService.getInstance();
            BotDetectionRequest request = service.buildRequestFromIdentityContext(context.getFlowType(),
                    context.getContextIdentifier(), context.getTenantDomain(), context.getApplicationId());
            BotDetectionDecision decision = service.getDecision(request);
            action = decision.getAction();
            context.setProperty(BotDetectionService.DECISION_PROPERTY, action.name());
            if (decision.getReference() != null) {
                context.setProperty(BotDetectionService.REFERENCE_PROPERTY, decision.getReference());
            }
            if (log.isDebugEnabled()) {
                log.debug("Stored bot detection decision " + decision + " for flow " +
                        context.getContextIdentifier());
            }
        }

        switch (action) {
            case ALLOW:
                removeCaptchaComponents(step.getData().getComponents());
                break;
            case BLOCK:
                throw getBlockedException(context);
            default:
                addCaptchaKeys(step, context);
        }
    }

    private static BotDetectionDecision.Action getStoredDecision(FlowExecutionContext context) {

        Object stored = context.getProperty(BotDetectionService.DECISION_PROPERTY);
        return stored == null ? null : BotDetectionDecision.Action.fromValue(stored.toString());
    }

    private static boolean hasCaptchaComponent(List<ComponentDTO> components) {

        if (components == null) {
            return false;
        }
        for (ComponentDTO component : components) {
            if (isCaptchaComponent(component) || hasCaptchaComponent(component.getComponents())) {
                return true;
            }
        }
        return false;
    }

    private static void removeCaptchaComponents(List<ComponentDTO> components) {

        if (components == null) {
            return;
        }
        Iterator<ComponentDTO> iterator = components.iterator();
        while (iterator.hasNext()) {
            ComponentDTO component = iterator.next();
            if (isCaptchaComponent(component)) {
                iterator.remove();
            } else {
                removeCaptchaComponents(component.getComponents());
            }
        }
    }

    private static boolean isCaptchaComponent(ComponentDTO component) {

        return component != null &&
                org.wso2.carbon.identity.flow.mgt.Constants.ComponentTypes.CAPTCHA.equals(component.getType());
    }

    private static FlowEngineClientException getBlockedException(FlowExecutionContext context) {

        log.warn("Flow " + context.getContextIdentifier() + " of type " + context.getFlowType() +
                " was blocked by bot detection.");
        return new FlowEngineClientException(BOT_DETECTION_BLOCKED_ERROR_CODE, BOT_DETECTION_BLOCKED_MESSAGE,
                BOT_DETECTION_BLOCKED_DESCRIPTION);
    }

    private boolean isReCaptchaDisabled(FlowExecutionContext context) {

        return !CaptchaUtil.isReCaptchaEnabledForFlow(getCaptchaGovernanceConfigKey(context.getFlowType()),
                context.getTenantDomain());
    }

    private void addCaptchaKeys(FlowExecutionStep step, FlowExecutionContext context) {

        if (step.getData().getComponents() == null) {
            return;
        }

        ComponentDTO componentDTO = findCaptchaComponent(step.getData().getComponents());
        if (componentDTO == null) {
            return;
        }
        /*  Currently, we are only supporting reCaptcha. When generic captcha support is added,
        this needs to be updated. */
        componentDTO.addConfig(CAPTCHA_KEY, CaptchaUtil.reCaptchaSiteKey());
        componentDTO.addConfig(CAPTCHA_URL, CaptchaUtil.reCaptchaAPIURL());
        componentDTO.addConfig(RECAPTCHA_TYPE, CaptchaUtil.getReCaptchaType());
        context.setProperty(CAPTCHA_ENABLED, true);
        step.getData().addAdditionalData(CAPTCHA_ENABLED, String.valueOf(true));
        context.getCurrentStepInputs().forEach(
                (key, value) -> value.add(CAPTCHA_RESPONSE)
        );
        context.getCurrentRequiredInputs().forEach(
                (key, value) -> value.add(CAPTCHA_RESPONSE)
        );
    }

    /**
     * Find the first CAPTCHA component, including one nested in a FORM, as the flow builder places it.
     */
    private static ComponentDTO findCaptchaComponent(List<ComponentDTO> components) {

        if (components == null) {
            return null;
        }
        for (ComponentDTO component : components) {
            if (isCaptchaComponent(component)) {
                return component;
            }
            ComponentDTO nested = findCaptchaComponent(component == null ? null : component.getComponents());
            if (nested != null) {
                return nested;
            }
        }
        return null;
    }

    private void validateCaptcha(FlowExecutionContext flowExecutionContext) throws FlowEngineException {

        Map<String, Object> properties = flowExecutionContext.getProperties();
        Map<String, String> userInputData = flowExecutionContext.getUserInputData();

        // Check if captcha is enabled for the current step.
        if (!Boolean.TRUE.equals(properties.get(CAPTCHA_ENABLED))) {
            return;
        }

        flowExecutionContext.setProperty(CAPTCHA_ENABLED, false);
        String captchaResponse = userInputData.get(CAPTCHA_RESPONSE);
        String flowId = flowExecutionContext.getContextIdentifier();
        if (captchaResponse == null || captchaResponse.isEmpty()) {
            throw getFlowEngineClientException(flowId, flowExecutionContext.getFlowType());
        }

        try {
            // The bot detection provider verifies the token when it supports it; otherwise IS checks it with Google.
            Boolean verified = verifyWithBotDetection(flowExecutionContext, captchaResponse);
            boolean valid = verified != null ? verified : CaptchaUtil.isValidCaptcha(captchaResponse);
            if (!valid) {
                throw getFlowEngineClientException(flowId, flowExecutionContext.getFlowType());
            }
            if (BotDetectionService.getInstance().isEnabled()) {
                // Remember the pass, so later pages of this flow aren't challenged again.
                flowExecutionContext.setProperty(BotDetectionService.CAPTCHA_PASSED_PROPERTY, true);
            }
        } catch (CaptchaClientException e) {
            throw getFlowEngineClientException(flowId, flowExecutionContext.getFlowType());
        } catch (CaptchaException e) {
            throw getFlowEngineServerException(flowId, flowExecutionContext.getFlowType());
        }
    }

    private static Boolean verifyWithBotDetection(FlowExecutionContext context, String token) {

        BotDetectionService service = BotDetectionService.getInstance();
        if (!service.isEnabled()) {
            return null;
        }
        Object reference = context.getProperty(BotDetectionService.REFERENCE_PROPERTY);
        BotDetectionRequest request = service.buildRequestFromIdentityContext(context.getFlowType(),
                        context.getContextIdentifier(), context.getTenantDomain(), context.getApplicationId())
                .setCaptchaToken(token)
                .setReference(reference == null ? null : reference.toString());
        return service.verify(request);
    }

    private static FlowEngineServerException getFlowEngineServerException(String flowId, String flowType) {

        return new FlowEngineServerException(
                Constants.ErrorMessages.ERROR_CODE_CAPTCHA_VERIFICATION_FAILURE.getCode(),
                Constants.ErrorMessages.ERROR_CODE_CAPTCHA_VERIFICATION_FAILURE.getMessage(),
                String.format(Constants.ErrorMessages.ERROR_CODE_CAPTCHA_VERIFICATION_FAILURE.getDescription(),
                        flowType, flowId)
        );
    }

    private static FlowEngineClientException getFlowEngineClientException(String flowId, String flowType) {

        return new FlowEngineClientException(Constants.ErrorMessages.ERROR_CODE_INVALID_CAPTCHA.getCode(),
                Constants.ErrorMessages.ERROR_CODE_INVALID_CAPTCHA.getMessage(),
                String.format(Constants.ErrorMessages.ERROR_CODE_INVALID_CAPTCHA.getDescription(), flowType, flowId));
    }

    private String getCaptchaGovernanceConfigKey(String flowType) {

        if (FlowTypes.PASSWORD_RECOVERY.getType().equals(flowType)) {
            return PASSWORD_RECOVERY_CAPTCHA_GOVERNANCE_CONFIG_KEY;
        }
        if (FlowTypes.REGISTRATION.getType().equals(flowType)) {
            return SELF_REGISTRATION_CAPTCHA_GOVERNANCE_CONFIG_KEY;
        }
        return CAPTCHA_GOVERNANCE_CONFIG_KEY;
    }
}
