/*
 * Copyright (c) 2025, WSO2 LLC. (https://www.wso2.com).
 *
 * WSO2 LLC. licenses this file to you under the Apache License,
 * Version 2.0 (the "License"); you may not use this file except
 * in compliance with the License.
 * You may obtain a copy of the License at
 *
 *      http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing,
 * software distributed under the License is distributed on an
 * "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
 * KIND, either express or implied. See the License for the
 * specific language governing permissions and limitations
 * under the License.
 */

package org.wso2.carbon.identity.recovery.executor;

import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.MockedStatic;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.BeforeMethod;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;
import org.wso2.carbon.consent.mgt.core.ConsentManager;
import org.wso2.carbon.consent.mgt.core.exception.ConsentManagementException;
import org.wso2.carbon.consent.mgt.core.model.PIICategory;
import org.wso2.carbon.consent.mgt.core.model.ReceiptInput;
import org.wso2.carbon.consent.mgt.core.util.ConsentReceiptUtils;
import org.wso2.carbon.context.PrivilegedCarbonContext;
import org.wso2.carbon.identity.action.execution.api.model.ActionType;
import org.wso2.carbon.identity.action.execution.api.model.Error;
import org.wso2.carbon.identity.action.execution.api.model.ErrorStatus;
import org.wso2.carbon.identity.action.execution.api.model.FailedStatus;
import org.wso2.carbon.identity.action.execution.api.model.Failure;
import org.wso2.carbon.identity.action.execution.api.model.FlowContext;
import org.wso2.carbon.identity.action.execution.api.model.SuccessStatus;
import org.wso2.carbon.identity.action.execution.api.service.ActionExecutorService;
import org.wso2.carbon.identity.application.authentication.framework.util.FrameworkUtils;
import org.wso2.carbon.identity.central.log.mgt.utils.LoggerUtils;
import org.wso2.carbon.identity.application.common.IdentityApplicationManagementException;
import org.wso2.carbon.identity.application.common.model.ApplicationBasicInfo;
import org.wso2.carbon.identity.application.common.model.User;
import org.wso2.carbon.identity.application.mgt.ApplicationManagementService;
import org.wso2.carbon.identity.claim.metadata.mgt.ClaimMetadataManagementService;
import org.wso2.carbon.identity.claim.metadata.mgt.model.LocalClaim;
import org.wso2.carbon.identity.claim.metadata.mgt.util.ClaimConstants;
import org.wso2.carbon.identity.common.testng.WithCarbonHome;
import org.wso2.carbon.identity.core.context.IdentityContext;
import org.wso2.carbon.identity.core.context.model.Flow;
import org.wso2.carbon.identity.core.util.IdentityTenantUtil;
import org.wso2.carbon.identity.core.util.IdentityUtil;
import org.wso2.carbon.identity.event.IdentityEventConstants;
import org.wso2.carbon.identity.event.IdentityEventException;
import org.wso2.carbon.identity.event.event.Event;
import org.wso2.carbon.identity.event.services.IdentityEventService;
import org.wso2.carbon.identity.flow.execution.engine.Constants;
import org.wso2.carbon.identity.flow.execution.engine.exception.FlowEngineException;
import org.wso2.carbon.identity.flow.execution.engine.model.ExecutorResponse;
import org.wso2.carbon.identity.flow.execution.engine.model.FlowExecutionContext;
import org.wso2.carbon.identity.flow.execution.engine.model.FlowUser;
import org.wso2.carbon.identity.flow.execution.engine.util.FlowExecutionEngineUtils;
import org.wso2.carbon.identity.governance.IdentityMgtConstants;
import org.wso2.carbon.identity.recovery.IdentityRecoveryConstants;
import org.wso2.carbon.identity.recovery.internal.IdentityRecoveryServiceDataHolder;
import org.wso2.carbon.identity.recovery.util.Utils;
import org.wso2.carbon.identity.recovery.util.RegistrationCompletionDeferral;
import org.wso2.carbon.identity.user.action.api.constant.UserActionError;
import org.wso2.carbon.identity.user.action.api.exception.UserActionExecutionClientException;
import org.wso2.carbon.identity.user.action.api.model.UserActionContext;
import org.wso2.carbon.identity.user.action.api.model.UserActionRequestDTO;
import org.wso2.carbon.identity.user.profile.mgt.association.federation.FederatedAssociationManager;
import org.wso2.carbon.user.api.UserRealm;
import org.wso2.carbon.user.core.UserCoreConstants;
import org.wso2.carbon.user.core.UserStoreClientException;
import org.wso2.carbon.user.core.UserStoreException;
import org.wso2.carbon.user.core.common.AbstractUserStoreManager;
import org.wso2.carbon.user.core.service.RealmService;
import org.wso2.carbon.user.core.util.UserCoreUtil;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.testng.Assert.assertEquals;
import static org.testng.Assert.assertNotNull;
import static org.testng.Assert.assertNull;
import static org.testng.Assert.assertSame;
import static org.testng.Assert.assertTrue;
import static org.wso2.carbon.identity.application.authentication.framework.util.FrameworkConstants.EMAIL_ADDRESS_CLAIM;
import static org.wso2.carbon.identity.flow.execution.engine.Constants.ExecutorStatus.STATUS_COMPLETE;
import static org.wso2.carbon.identity.flow.execution.engine.Constants.ExecutorStatus.STATUS_ERROR;
import static org.wso2.carbon.identity.flow.execution.engine.Constants.ExecutorStatus.STATUS_USER_ERROR;
import static org.wso2.carbon.identity.flow.execution.engine.Constants.PASSWORD_KEY;
import static org.wso2.carbon.identity.flow.execution.engine.Constants.USERNAME_CLAIM_URI;
import static org.wso2.carbon.identity.flow.mgt.Constants.FlowTypes.INVITED_USER_REGISTRATION;
import static org.wso2.carbon.identity.flow.mgt.Constants.FlowTypes.PASSWORD_RECOVERY;
import static org.wso2.carbon.identity.flow.mgt.Constants.FlowTypes.PROFILE_UPDATE;
import static org.wso2.carbon.identity.flow.mgt.Constants.FlowTypes.REGISTRATION;
import static org.wso2.carbon.identity.recovery.IdentityRecoveryConstants.CONFIRMATION_CODE_INPUT;
import static org.wso2.carbon.identity.recovery.IdentityRecoveryConstants.EMAIL_VERIFIED_CLAIM;
import static org.wso2.carbon.identity.recovery.IdentityRecoveryConstants.MOBILE_NUMBER_CLAIM;
import static org.wso2.carbon.identity.recovery.IdentityRecoveryConstants.MOBILE_VERIFIED_CLAIM;
import static org.wso2.carbon.identity.recovery.IdentityRecoveryConstants.RECOVERY_SCENARIO;
import static org.wso2.carbon.identity.recovery.IdentityRecoveryConstants.VERIFIED_EMAIL_ADDRESSES_CLAIM;
import static org.wso2.carbon.identity.recovery.IdentityRecoveryConstants.VERIFIED_MOBILE_NUMBERS_CLAIM;
import static org.wso2.carbon.identity.recovery.executor.ExecutorConstants.DISPLAY_CLAIM_AVAILABILITY_CONFIG;
import static org.wso2.carbon.identity.recovery.executor.ExecutorConstants.ExecutorErrorMessages.ERROR_CODE_INVALID_USERNAME;
import static org.wso2.carbon.identity.recovery.executor.ExecutorConstants.ExecutorErrorMessages.ERROR_CODE_PASSWORD_HISTORY_VIOLATION;
import static org.wso2.carbon.identity.recovery.executor.ExecutorConstants.ExecutorErrorMessages.ERROR_CODE_PRE_UPDATE_PROFILE_ACTION_VALIDATION_FAILURE;
import static org.wso2.carbon.identity.recovery.executor.ExecutorConstants.ExecutorErrorMessages.ERROR_CODE_USERNAME_ALREADY_EXISTS;
import static org.wso2.carbon.identity.recovery.executor.ExecutorConstants.ExecutorErrorMessages.ERROR_CODE_USER_EXISTENCE_CHECK_FAILURE;
import static org.wso2.carbon.identity.recovery.executor.ExecutorConstants.ExecutorErrorMessages.ERROR_CODE_USER_ONBOARD_FAILURE;
import static org.wso2.carbon.identity.recovery.executor.ExecutorConstants.ExecutorErrorMessages.ERROR_CODE_USER_PROFILE_UPDATE_FAILURE;
import static org.wso2.carbon.identity.recovery.executor.ExecutorConstants.ExecutorErrorMessages.ERROR_CODE_USER_PROVISIONING_FAILURE;
import static org.wso2.carbon.identity.recovery.executor.ExecutorConstants.REGISTRATION_DEFAULT_USER_STORE_CONFIG;

/**
 * Unit tests for {@link UserProvisioningExecutor}.
 */
@WithCarbonHome
public class UserProvisioningExecutorTest {

    private static final String TENANT_DOMAIN = "carbon.super";
    private static final String USERNAME = "testuser";
    private static final String EMAIL = "testuser@example.com";
    private static final String PASSWORD = "Password123!";
    private static final String USER_ID = "abc123";
    private static final String CONTEXT_ID = "context-123";
    private static final String PRIMARY_DOMAIN = "PRIMARY";
    private static final String SECONDARY_DOMAIN = "SECONDARY";
    private static final String WSO2_CLAIM_DIALECT = "http://wso2.org/claims/";
    private static final String GIVEN_NAME_CLAIM = WSO2_CLAIM_DIALECT + "givenname";
    private static final int TENANT_ID = 1234;

    private UserProvisioningExecutor executor;
    private MockedStatic<IdentityRecoveryServiceDataHolder> mockedDataHolder;
    private MockedStatic<IdentityTenantUtil> mockedIdentityTenantUtil;
    private MockedStatic<IdentityUtil> mockedIdentityUtil;
    private MockedStatic<FlowExecutionEngineUtils> mockedFlowEngineUtils;
    private MockedStatic<UserCoreUtil> mockedUserCoreUtil;
    private MockedStatic<FrameworkUtils> mockedFrameworkUtils;
    private MockedStatic<PrivilegedCarbonContext> mockedPrivilegedCarbonContext;
    private MockedStatic<ConsentReceiptUtils> mockedConsentReceiptUtils;
    private MockedStatic<LoggerUtils> mockedLoggerUtils;

    @Mock
    private ApplicationManagementService applicationManagementService;

    private FederatedAssociationManager federatedAssociationManager;

    @BeforeMethod
    public void setUp() throws IdentityApplicationManagementException {

        executor = new UserProvisioningExecutor();
        mockedDataHolder = mockStatic(IdentityRecoveryServiceDataHolder.class);
        mockedIdentityTenantUtil = mockStatic(IdentityTenantUtil.class);
        mockedIdentityUtil = mockStatic(IdentityUtil.class);
        mockedFlowEngineUtils = mockStatic(FlowExecutionEngineUtils.class);
        mockedUserCoreUtil = mockStatic(UserCoreUtil.class);
        mockedFrameworkUtils = mockStatic(FrameworkUtils.class);
        mockedPrivilegedCarbonContext = mockStatic(PrivilegedCarbonContext.class);
        mockedConsentReceiptUtils = mockStatic(ConsentReceiptUtils.class);
        mockedLoggerUtils = mockStatic(LoggerUtils.class);
        mockedLoggerUtils.when(LoggerUtils::isDiagnosticLogsEnabled).thenReturn(false);
        applicationManagementService = mock(ApplicationManagementService.class);
        federatedAssociationManager = mock(FederatedAssociationManager.class);
    }

    @AfterMethod
    public void tearDown() {

        mockedDataHolder.close();
        mockedIdentityTenantUtil.close();
        mockedIdentityUtil.close();
        mockedFlowEngineUtils.close();
        mockedUserCoreUtil.close();
        mockedFrameworkUtils.close();
        mockedPrivilegedCarbonContext.close();
        mockedConsentReceiptUtils.close();
        mockedLoggerUtils.close();
    }

    @Test
    public void testGetName() {

        assertEquals(executor.getName(), "UserProvisioningExecutor");
    }

    @Test
    public void testGetInitiationData() {

        List<String> initiationData = executor.getInitiationData();
        assertNotNull(initiationData);
        assertTrue(initiationData.isEmpty());
    }

    @Test
    public void testRollback() throws FlowEngineException {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        ExecutorResponse response = executor.rollback(context);
        assertNull(response);
    }

    @Test
    public void testRollbackDeletesTheProvisionedUser() throws Exception {

        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        FlowExecutionContext context = buildContextWithProvisionedUser();
        FlowUser flowUser = context.getFlowUser();
        flowUser.setUsername(USERNAME);
        flowUser.getClaims().put(EMAIL_ADDRESS_CLAIM, EMAIL);
        try (RegistrationCompletionDeferral.Scope ignored = RegistrationCompletionDeferral.begin(context)) {
            RegistrationCompletionDeferral.defer(TENANT_DOMAIN, "EMAIL", false, true, true);
        }

        ExecutorResponse response = executor.rollback(context);
        executor.rollback(context);

        assertNull(response);
        verify(userStoreManager).deleteUserWithID(USER_ID);
        assertNull(context.getProperty("provisionedUserId"));
        assertTrue(context.getProperties().isEmpty());
        assertNull(flowUser.getUserId());
        assertSame(context.getFlowUser(), flowUser);
        assertEquals(flowUser.getUsername(), USERNAME);
        assertEquals(flowUser.getClaims().get(EMAIL_ADDRESS_CLAIM), EMAIL);
        assertEquals(flowUser.getUserStoreDomain(), PRIMARY_DOMAIN);
    }

    @Test
    public void testRollbackPreservesADifferentFlowUserId() throws Exception {

        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        FlowExecutionContext context = buildContextWithProvisionedUser();
        String existingUserId = "existing-user-id";
        context.getFlowUser().setUserId(existingUserId);

        executor.rollback(context);

        verify(userStoreManager).deleteUserWithID(USER_ID);
        assertNull(context.getProperty("provisionedUserId"));
        assertEquals(context.getFlowUser().getUserId(), existingUserId);
    }

    @Test
    public void testRollbackDeletesNothingWithoutAProvisionedUser() throws Exception {

        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        FlowExecutionContext context = buildContextWithProvisionedUser();
        context.getProperties().remove("provisionedUserId");

        executor.rollback(context);

        verify(userStoreManager, never()).deleteUserWithID(anyString());
        assertEquals(context.getFlowUser().getUserId(), USER_ID);
    }

    @Test
    public void testRollbackFailureIsLoggedNotThrown() throws Exception {

        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        doThrow(new UserStoreException("Delete failed")).when(userStoreManager).deleteUserWithID(USER_ID);
        FlowExecutionContext context = buildContextWithProvisionedUser();

        ExecutorResponse response = executor.rollback(context);

        assertNull(response);
        verify(userStoreManager).deleteUserWithID(USER_ID);
        assertEquals(context.getProperty("provisionedUserId"), USER_ID);
        assertEquals(context.getFlowUser().getUserId(), USER_ID);
    }

    @Test
    public void testExecuteWithRegistrationFlow() throws Exception {

        // Setup context and user
        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);

        Map<String, String> userInputData = new HashMap<>();
        userInputData.put(WSO2_CLAIM_DIALECT + "givenname", "John");
        userInputData.put(WSO2_CLAIM_DIALECT + "lastname", "Doe");

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(userInputData);
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        // Setup mocks
        setupUserStoreManagerMocks();

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(flowUser).setUserStoreDomain(PRIMARY_DOMAIN);
        verify(flowUser).setUserId(USER_ID);
        verify(context).setProperty("provisionedUserId", USER_ID);
    }

    @Test
    public void testExecuteWithNonRegistrationFlow() throws Exception {

        // Setup context and user
        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);

        String givenNameClaim = WSO2_CLAIM_DIALECT + "givenname";
        Map<String, String> userInputData = new HashMap<>();
        userInputData.put(givenNameClaim, "John");
        flowUser.getClaims().put(givenNameClaim, "John");
        when(flowUser.getUpdatedClaimUris()).thenReturn(Collections.singleton(givenNameClaim));

        when(context.getFlowType()).thenReturn(PASSWORD_RECOVERY.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(userInputData);
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        // Setup mocks
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        // The password write now happens in this executor for non-registration flows.
        verify(userStoreManager).updateCredentialByAdmin(eq(USERNAME), any(char[].class));
        verify(userStoreManager).setUserClaimValues(eq(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME),
                eq(Collections.singletonMap(givenNameClaim, "John")), isNull());
        // Only a registration creates a user, so no other flow records one for a rollback to delete.
        verify(context, never()).setProperty(eq("provisionedUserId"), any());
    }

    @Test
    public void testExecuteReturnsUserErrorWhenPasswordViolatesHistory() throws Exception {

        String historyViolationMessage = "This password has been used in recent history. Please choose a different " +
                "password";
        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);

        when(context.getFlowType()).thenReturn(PASSWORD_RECOVERY.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        // The user store listener rethrows the violation without its error code, keeping it only in the cause.
        doThrow(new UserStoreException(historyViolationMessage, new IdentityEventException(
                IdentityMgtConstants.ErrorMessages.ERROR_CODE_HISTORY_VIOLATE.getCode(), historyViolationMessage)))
                .when(userStoreManager).updateCredentialByAdmin(eq(USERNAME), any(char[].class));

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_USER_ERROR);
        assertEquals(response.getErrorCode(), ERROR_CODE_PASSWORD_HISTORY_VIOLATION.getCode());
        assertEquals(response.getErrorDescription(), historyViolationMessage);
    }

    @Test
    public void testExecuteReturnsErrorWhenPasswordUpdateFailsForAnotherReason() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);

        when(context.getFlowType()).thenReturn(PASSWORD_RECOVERY.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        doThrow(new UserStoreException("User store connection error"))
                .when(userStoreManager).updateCredentialByAdmin(eq(USERNAME), any(char[].class));

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_ERROR);
        assertNull(response.getErrorCode());
    }

    @Test
    public void testExecuteProfileUpdateUsesFlowUserStoreDomain() throws Exception {

        FlowExecutionContext context = buildContextWithUpdatedClaim(PROFILE_UPDATE.getType(), GIVEN_NAME_CLAIM, "John");
        when(context.getFlowUser().getUserStoreDomain()).thenReturn(PRIMARY_DOMAIN);
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        setupPreUpdateProfileActionMocks(false);
        // A default registration user store must not override the user store of an existing user.
        mockedIdentityUtil.when(() -> IdentityUtil.getProperty(REGISTRATION_DEFAULT_USER_STORE_CONFIG))
                .thenReturn(SECONDARY_DOMAIN);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(userStoreManager, never()).getSecondaryUserStoreManager(anyString());
        verify(userStoreManager).setUserClaimValues(eq(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME),
                eq(Collections.singletonMap(GIVEN_NAME_CLAIM, "John")), isNull());
    }

    @Test
    public void testExecuteWithUsernamePatternValidationSkipped() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(true);

        setupUserStoreManagerMocks();

        executor.execute(context);

        mockedUserCoreUtil.verify(() -> UserCoreUtil.setSkipUsernamePatternValidationThreadLocal(true));
    }

    @Test
    public void testExecuteWithSecondaryUserStore() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        String secondaryUsername = SECONDARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME;
        FlowUser flowUser = createTestFlowUser(secondaryUsername);

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        // Setup mocks for secondary user store
        IdentityRecoveryServiceDataHolder dataHolder = mock(IdentityRecoveryServiceDataHolder.class);
        RealmService realmService = mock(RealmService.class);
        UserRealm userRealm = mock(UserRealm.class);
        AbstractUserStoreManager primaryUserStoreManager = mock(AbstractUserStoreManager.class);
        AbstractUserStoreManager secondaryUserStoreManager = mock(AbstractUserStoreManager.class);

        mockedDataHolder.when(IdentityRecoveryServiceDataHolder::getInstance).thenReturn(dataHolder);
        when(dataHolder.getRealmService()).thenReturn(realmService);
        when(dataHolder.getApplicationManagementService()).thenReturn(applicationManagementService);

        ApplicationBasicInfo testApp = new ApplicationBasicInfo();
        testApp.setUuid("app-uuid-001");
        testApp.setApplicationName("testApp");
        testApp.setAccessUrl("https://myapp.com");

        ApplicationBasicInfo myAccount = new ApplicationBasicInfo();
        myAccount.setUuid("my-app-uuid");
        myAccount.setApplicationName("My Account");
        myAccount.setAccessUrl("https://myaccount.com");

        when(applicationManagementService.getApplicationBasicInfoByName(eq("My Account"),
                anyString())).thenReturn(myAccount);
        when(applicationManagementService.getApplicationBasicInfoByResourceId(eq("app-uuid-001"),
                anyString())).thenReturn(testApp);

        when(realmService.getTenantUserRealm(anyInt())).thenReturn(userRealm);
        when(userRealm.getUserStoreManager()).thenReturn(primaryUserStoreManager);
        when(primaryUserStoreManager.getSecondaryUserStoreManager(SECONDARY_DOMAIN))
                .thenReturn(secondaryUserStoreManager);
        when(secondaryUserStoreManager.getUserIDFromUserName(USERNAME)).thenReturn(USER_ID);

        mockedIdentityTenantUtil.when(() -> IdentityTenantUtil.getTenantId(TENANT_DOMAIN)).thenReturn(TENANT_ID);
        mockedIdentityUtil.when(IdentityUtil::getPrimaryDomainName).thenReturn(PRIMARY_DOMAIN);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
    }

    @Test
    public void testExecuteWithUsernameFromEmailClaim() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = new FlowUser();
        flowUser.addClaim(EMAIL_ADDRESS_CLAIM, EMAIL);

        Map<String, char[]> credentials = new HashMap<>();
        credentials.put(PASSWORD_KEY, PASSWORD.toCharArray());
        flowUser.setUserCredentials(credentials);

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        setupUserStoreManagerMocks();
        mockedFlowEngineUtils.when(() -> FlowExecutionEngineUtils.isEmailUsernameValidator(TENANT_DOMAIN))
                .thenReturn(true);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        assertEquals(flowUser.getUsername(), EMAIL);
    }

    @Test
    public void testExecuteWithRandomUsernameGeneration() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = new FlowUser();

        Map<String, char[]> credentials = new HashMap<>();
        credentials.put(PASSWORD_KEY, PASSWORD.toCharArray());
        flowUser.setUserCredentials(credentials);

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        setupUserStoreManagerMocks();
        mockedFlowEngineUtils.when(() -> FlowExecutionEngineUtils.isEmailUsernameValidator(TENANT_DOMAIN))
                .thenReturn(false);
        mockedIdentityUtil.when(IdentityUtil::isEmailUsernameEnabled).thenReturn(false);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        assertNotNull(flowUser.getUsername());
        // Verify that the username pattern validation is skipped for random username.
        mockedUserCoreUtil.verify(() -> UserCoreUtil.setSkipUsernamePatternValidationThreadLocal(true));
    }

    @Test
    public void testExecuteWithUsernameAlreadyExistsWithoutDisplayClaim() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);
        mockedIdentityTenantUtil.when(() ->
                IdentityUtil.getProperty(DISPLAY_CLAIM_AVAILABILITY_CONFIG)).thenReturn("false");

        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        doThrow(new UserStoreException("30004 - UserAlreadyExistingUsername testUser already exists in the system. " +
                "Please pick another username."))
                .when(userStoreManager).addUser(anyString(), anyString(), any(), any(Map.class), isNull());

        ExecutorResponse response = executor.execute(context);
        assertEquals(response.getResult(), STATUS_USER_ERROR);
        assertEquals(response.getErrorCode(), ERROR_CODE_USER_PROVISIONING_FAILURE.getCode());
    }

    @Test
    public void testExecuteWithUsernameAlreadyExistsWithDisplayClaim() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);
        mockedIdentityTenantUtil.when(() ->
                IdentityUtil.getProperty(DISPLAY_CLAIM_AVAILABILITY_CONFIG)).thenReturn("true");

        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        doThrow(new UserStoreException("30004 - UserAlreadyExistingUsername testUser already exists in the system. " +
                "Please pick another username."))
                .when(userStoreManager).addUser(anyString(), anyString(), any(), any(Map.class), isNull());

        ExecutorResponse response = executor.execute(context);
        assertEquals(response.getResult(), STATUS_USER_ERROR);
        assertEquals(response.getErrorCode(), ERROR_CODE_USERNAME_ALREADY_EXISTS.getCode());
    }

    @Test
    public void testExecuteWithPreUpdatePasswordActionFailure() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        UserActionExecutionClientException clientException = new UserActionExecutionClientException(
                "USER-ACTION-PRE-UPDATE-PASSWORD-60001",
                "PRE_UPDATE_PASSWORD_ACTION_EXECUTION_FAILED",
                "Action failed");
        doThrow(clientException).when(userStoreManager).addUser(anyString(), anyString(),
                any(), any(Map.class), isNull());

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_USER_ERROR);
        assertNotNull(response.getErrorCode());
    }

    @Test
    public void testExecuteWithFederatedAssociations() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);
        Map<String, String> federatedAssociations = new HashMap<>();
        federatedAssociations.put("testIdP", "testSubjectId");
        when(flowUser.getFederatedAssociations()).thenReturn(federatedAssociations);

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        // Setup complete mocks including federated association manager
        IdentityRecoveryServiceDataHolder dataHolder = mock(IdentityRecoveryServiceDataHolder.class);
        RealmService realmService = mock(RealmService.class);
        UserRealm userRealm = mock(UserRealm.class);
        AbstractUserStoreManager userStoreManager = mock(AbstractUserStoreManager.class);
        FederatedAssociationManager fedAssociationManager = mock(FederatedAssociationManager.class);

        mockedDataHolder.when(IdentityRecoveryServiceDataHolder::getInstance).thenReturn(dataHolder);
        when(dataHolder.getRealmService()).thenReturn(realmService);
        when(dataHolder.getApplicationManagementService()).thenReturn(applicationManagementService);

        ApplicationBasicInfo testApp = new ApplicationBasicInfo();
        testApp.setUuid("app-uuid-001");
        testApp.setApplicationName("testApp");
        testApp.setAccessUrl("https://myapp.com");

        ApplicationBasicInfo myAccount = new ApplicationBasicInfo();
        myAccount.setUuid("my-app-uuid");
        myAccount.setApplicationName("My Account");
        myAccount.setAccessUrl("https://myaccount.com");

        when(applicationManagementService.getApplicationBasicInfoByName(eq("My Account"),
                anyString())).thenReturn(myAccount);
        when(applicationManagementService.getApplicationBasicInfoByResourceId(eq("app-uuid-001"),
                anyString())).thenReturn(testApp);

        when(dataHolder.getFederatedAssociationManager()).thenReturn(fedAssociationManager);
        when(realmService.getTenantUserRealm(anyInt())).thenReturn(userRealm);
        when(userRealm.getUserStoreManager()).thenReturn(userStoreManager);
        when(userStoreManager.getUserIDFromUserName(anyString())).thenReturn(USER_ID);

        mockedIdentityTenantUtil.when(() -> IdentityTenantUtil.getTenantId(TENANT_DOMAIN)).thenReturn(TENANT_ID);
        mockedIdentityUtil.when(IdentityUtil::getPrimaryDomainName).thenReturn(PRIMARY_DOMAIN);
        mockedIdentityUtil.when(() -> IdentityUtil.addDomainToName(anyString(), anyString()))
                .thenReturn(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(fedAssociationManager).createFederatedAssociation(any(User.class), eq("testIdP"), eq("testSubjectId"));
    }

    @Test
    public void testExecuteWithEmptyFederatedAssociations() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);
        Map<String, String> federatedAssociations = new HashMap<>();
        federatedAssociations.put("", ""); // Empty associations should be skipped
        when(flowUser.getFederatedAssociations()).thenReturn(federatedAssociations);

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        // Setup complete mocks including federated association manager
        IdentityRecoveryServiceDataHolder dataHolder = mock(IdentityRecoveryServiceDataHolder.class);
        RealmService realmService = mock(RealmService.class);
        UserRealm userRealm = mock(UserRealm.class);
        AbstractUserStoreManager userStoreManager = mock(AbstractUserStoreManager.class);
        FederatedAssociationManager fedAssociationManager = mock(FederatedAssociationManager.class);

        mockedDataHolder.when(IdentityRecoveryServiceDataHolder::getInstance).thenReturn(dataHolder);
        when(dataHolder.getRealmService()).thenReturn(realmService);
        when(dataHolder.getApplicationManagementService()).thenReturn(applicationManagementService);

        ApplicationBasicInfo testApp = new ApplicationBasicInfo();
        testApp.setUuid("app-uuid-001");
        testApp.setApplicationName("testApp");
        testApp.setAccessUrl("https://myapp.com");

        ApplicationBasicInfo myAccount = new ApplicationBasicInfo();
        myAccount.setUuid("my-app-uuid");
        myAccount.setApplicationName("My Account");
        myAccount.setAccessUrl("https://myaccount.com");

        when(applicationManagementService.getApplicationBasicInfoByName(eq("My Account"),
                anyString())).thenReturn(myAccount);
        when(applicationManagementService.getApplicationBasicInfoByResourceId(eq("app-uuid-001"),
                anyString())).thenReturn(testApp);

        when(dataHolder.getRealmService()).thenReturn(realmService);
        when(dataHolder.getFederatedAssociationManager()).thenReturn(fedAssociationManager);
        when(realmService.getTenantUserRealm(anyInt())).thenReturn(userRealm);
        when(userRealm.getUserStoreManager()).thenReturn(userStoreManager);
        when(userStoreManager.getUserIDFromUserName(anyString())).thenReturn(USER_ID);

        mockedIdentityTenantUtil.when(() -> IdentityTenantUtil.getTenantId(TENANT_DOMAIN)).thenReturn(TENANT_ID);
        mockedIdentityUtil.when(IdentityUtil::getPrimaryDomainName).thenReturn(PRIMARY_DOMAIN);
        mockedIdentityUtil.when(() -> IdentityUtil.addDomainToName(anyString(), anyString()))
                .thenReturn(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(fedAssociationManager, never()).createFederatedAssociation(any(User.class), anyString(), anyString());
    }

    @Test
    public void testResolveUserStoreDomainWithInternalDomain() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = new FlowUser();
        flowUser.setUsername("Internal/testuser");

        Map<String, char[]> credentials = new HashMap<>();
        credentials.put(PASSWORD_KEY, PASSWORD.toCharArray());
        flowUser.setUserCredentials(credentials);

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        // Setup mocks for internal domain
        IdentityRecoveryServiceDataHolder dataHolder = mock(IdentityRecoveryServiceDataHolder.class);
        RealmService realmService = mock(RealmService.class);
        UserRealm userRealm = mock(UserRealm.class);
        AbstractUserStoreManager primaryUserStoreManager = mock(AbstractUserStoreManager.class);
        AbstractUserStoreManager internalUserStoreManager = mock(AbstractUserStoreManager.class);

        mockedDataHolder.when(IdentityRecoveryServiceDataHolder::getInstance).thenReturn(dataHolder);
        when(dataHolder.getRealmService()).thenReturn(realmService);
        when(dataHolder.getApplicationManagementService()).thenReturn(applicationManagementService);

        ApplicationBasicInfo testApp = new ApplicationBasicInfo();
        testApp.setUuid("app-uuid-001");
        testApp.setApplicationName("testApp");
        testApp.setAccessUrl("https://myapp.com");

        ApplicationBasicInfo myAccount = new ApplicationBasicInfo();
        myAccount.setUuid("my-app-uuid");
        myAccount.setApplicationName("My Account");
        myAccount.setAccessUrl("https://myaccount.com");

        when(applicationManagementService.getApplicationBasicInfoByName(eq("My Account"),
                anyString())).thenReturn(myAccount);
        when(applicationManagementService.getApplicationBasicInfoByResourceId(eq("app-uuid-001"),
                anyString())).thenReturn(testApp);

        when(realmService.getTenantUserRealm(anyInt())).thenReturn(userRealm);
        when(userRealm.getUserStoreManager()).thenReturn(primaryUserStoreManager);
        when(primaryUserStoreManager.getSecondaryUserStoreManager("Internal"))
                .thenReturn(internalUserStoreManager);
        when(internalUserStoreManager.getUserIDFromUserName("testuser")).thenReturn(USER_ID);

        mockedIdentityTenantUtil.when(() -> IdentityTenantUtil.getTenantId(TENANT_DOMAIN)).thenReturn(TENANT_ID);
        mockedIdentityUtil.when(IdentityUtil::getPrimaryDomainName).thenReturn(PRIMARY_DOMAIN);
        mockedIdentityUtil.when(() -> IdentityUtil.addDomainToName(anyString(), anyString()))
                .thenReturn("Internal/testuser");
        mockedUserCoreUtil.when(() -> UserCoreUtil.removeDomainFromName(anyString())).thenReturn("testuser");

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(internalUserStoreManager).addUser(eq("Internal/testuser"), anyString(),
                any(), any(Map.class), any());
    }

    @Test
    public void testExecutePasswordRecoveryWithNonEmailUsernameSkipsValidationForExistingUser() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);

        when(context.getFlowType()).thenReturn(PASSWORD_RECOVERY.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        // Email username validation is enabled, but the username has no "@".
        // Since the user already exists the validation should be skipped.
        mockedIdentityUtil.when(IdentityUtil::isEmailUsernameEnabled).thenReturn(true);
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        when(userStoreManager.isExistingUser(USERNAME)).thenReturn(true);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
    }

    @Test
    public void testExecuteWithNonEmailUsernameFailsValidationForNonExistingUser() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);

        when(context.getFlowType()).thenReturn(PASSWORD_RECOVERY.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        // Email username validation is enabled, the username has no "@", and the user does not exist.
        // Validation should fire and return a user error.
        mockedIdentityUtil.when(IdentityUtil::isEmailUsernameEnabled).thenReturn(true);
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        when(userStoreManager.isExistingUser(USERNAME)).thenReturn(false);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_USER_ERROR);
        assertEquals(response.getErrorCode(), ERROR_CODE_INVALID_USERNAME.getCode());
    }

    @Test
    public void testIsExistingUserWithUserStoreDomainSet() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);
        when(flowUser.getUserStoreDomain()).thenReturn(SECONDARY_DOMAIN);

        when(context.getFlowType()).thenReturn(PASSWORD_RECOVERY.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        mockedIdentityUtil.when(IdentityUtil::isEmailUsernameEnabled).thenReturn(true);

        IdentityRecoveryServiceDataHolder dataHolder = mock(IdentityRecoveryServiceDataHolder.class);
        RealmService realmService = mock(RealmService.class);
        UserRealm userRealm = mock(UserRealm.class);
        AbstractUserStoreManager primaryStoreManager = mock(AbstractUserStoreManager.class);
        AbstractUserStoreManager secondaryStoreManager = mock(AbstractUserStoreManager.class);

        mockedDataHolder.when(IdentityRecoveryServiceDataHolder::getInstance).thenReturn(dataHolder);
        when(dataHolder.getRealmService()).thenReturn(realmService);
        when(realmService.getTenantUserRealm(anyInt())).thenReturn(userRealm);
        when(userRealm.getUserStoreManager()).thenReturn(primaryStoreManager);
        when(primaryStoreManager.getSecondaryUserStoreManager(SECONDARY_DOMAIN)).thenReturn(secondaryStoreManager);
        // User exists in secondary domain, so isExistingUser returns true and validation is skipped.
        when(secondaryStoreManager.isExistingUser(USERNAME)).thenReturn(true);

        mockedIdentityTenantUtil.when(() -> IdentityTenantUtil.getTenantId(TENANT_DOMAIN)).thenReturn(TENANT_ID);
        mockedIdentityUtil.when(IdentityUtil::getPrimaryDomainName).thenReturn(PRIMARY_DOMAIN);
        mockedIdentityUtil.when(() -> IdentityUtil.addDomainToName(anyString(), anyString()))
                .thenReturn(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(secondaryStoreManager).isExistingUser(USERNAME);
    }

    @Test
    public void testIsExistingUserThrowsExceptionOnUserStoreFailure() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);

        when(context.getFlowType()).thenReturn(PASSWORD_RECOVERY.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        mockedIdentityUtil.when(IdentityUtil::isEmailUsernameEnabled).thenReturn(true);
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        doThrow(new UserStoreException("User store connection error"))
                .when(userStoreManager).isExistingUser(USERNAME);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_ERROR);
        assertEquals(response.getErrorCode(), ERROR_CODE_USER_EXISTENCE_CHECK_FAILURE.getCode());
    }

    @Test
    public void testProcessUserConsentSkippedWhenConsentV2Disabled() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        mockedFrameworkUtils.when(FrameworkUtils::isConsentV2APIEnabled).thenReturn(false);

        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();

        executor.execute(context);

        // Consent processing should never start a tenant flow when V2 is disabled.
        mockedPrivilegedCarbonContext.verify(PrivilegedCarbonContext::startTenantFlow, org.mockito.Mockito.never());
    }

    @Test
    public void testProcessUserConsentWithAcceptedConsents() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUserWithConsents(USERNAME,
                Collections.singletonList("purpose-uuid-1"), Collections.emptyList(), "POLICY");

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        mockedFrameworkUtils.when(FrameworkUtils::isConsentV2APIEnabled).thenReturn(true);

        PrivilegedCarbonContext carbonContext = mock(PrivilegedCarbonContext.class);
        mockedPrivilegedCarbonContext.when(PrivilegedCarbonContext::getThreadLocalCarbonContext)
                .thenReturn(carbonContext);

        PIICategory piiCategory = new PIICategory("POLICY", null, false, "POLICY");
        ReceiptInput receiptInput = mock(ReceiptInput.class);

        ConsentManager consentManager = mock(ConsentManager.class);
        IdentityRecoveryServiceDataHolder dataHolder = setupUserStoreManagerMocksWithConsentManager(consentManager);

        mockedConsentReceiptUtils.when(() -> ConsentReceiptUtils.getDefaultPiiCategory(eq("POLICY"),
                eq(consentManager))).thenReturn(piiCategory);
        mockedConsentReceiptUtils.when(() -> ConsentReceiptUtils.buildReceiptInput(
                anyString(), anyString(), anyString(), any(), eq(false), any(), any(), anyString(),
                any(), eq(consentManager))).thenReturn(receiptInput);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(consentManager).addConsent(receiptInput);
    }

    @Test
    public void testProcessUserConsentWithRejectedConsents() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUserWithConsents(USERNAME,
                Collections.emptyList(), Collections.singletonList("purpose-uuid-2"), "POLICY");

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        mockedFrameworkUtils.when(FrameworkUtils::isConsentV2APIEnabled).thenReturn(true);

        PrivilegedCarbonContext carbonContext = mock(PrivilegedCarbonContext.class);
        mockedPrivilegedCarbonContext.when(PrivilegedCarbonContext::getThreadLocalCarbonContext)
                .thenReturn(carbonContext);

        PIICategory piiCategory = new PIICategory("POLICY", null, false, "POLICY");
        ReceiptInput receiptInput = mock(ReceiptInput.class);

        ConsentManager consentManager = mock(ConsentManager.class);
        setupUserStoreManagerMocksWithConsentManager(consentManager);

        mockedConsentReceiptUtils.when(() -> ConsentReceiptUtils.getDefaultPiiCategory(eq("POLICY"),
                eq(consentManager))).thenReturn(piiCategory);
        mockedConsentReceiptUtils.when(() -> ConsentReceiptUtils.buildReceiptInput(
                anyString(), anyString(), anyString(), any(), eq(true), any(), any(), anyString(),
                any(), eq(consentManager))).thenReturn(receiptInput);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(consentManager).addConsent(receiptInput);
    }

    @Test
    public void testProcessUserConsentWithNullPiiCategorySkipsRejectedConsents() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUserWithConsents(USERNAME,
                Collections.emptyList(), Collections.singletonList("purpose-uuid-3"), "POLICY");

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        mockedFrameworkUtils.when(FrameworkUtils::isConsentV2APIEnabled).thenReturn(true);

        PrivilegedCarbonContext carbonContext = mock(PrivilegedCarbonContext.class);
        mockedPrivilegedCarbonContext.when(PrivilegedCarbonContext::getThreadLocalCarbonContext)
                .thenReturn(carbonContext);

        ConsentManager consentManager = mock(ConsentManager.class);
        setupUserStoreManagerMocksWithConsentManager(consentManager);

        mockedConsentReceiptUtils.when(() -> ConsentReceiptUtils.getDefaultPiiCategory(eq("POLICY"),
                eq(consentManager))).thenReturn(null);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(consentManager, org.mockito.Mockito.never()).addConsent(any(ReceiptInput.class));
    }

    @Test
    public void testProcessUserConsentWithBlankAcceptedPurposeUuidReturnsUserError() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUserWithConsents(USERNAME,
                Collections.singletonList(""), Collections.emptyList(), "POLICY");

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        mockedFrameworkUtils.when(FrameworkUtils::isConsentV2APIEnabled).thenReturn(true);

        PrivilegedCarbonContext carbonContext = mock(PrivilegedCarbonContext.class);
        mockedPrivilegedCarbonContext.when(PrivilegedCarbonContext::getThreadLocalCarbonContext)
                .thenReturn(carbonContext);

        ConsentManager consentManager = mock(ConsentManager.class);
        setupUserStoreManagerMocksWithConsentManager(consentManager);

        mockedConsentReceiptUtils.when(() -> ConsentReceiptUtils.getDefaultPiiCategory(anyString(),
                any())).thenReturn(new PIICategory("POLICY", null, false, "POLICY"));

        // FlowExecutionEngineUtils.handleClientException wraps as FlowEngineClientException.
        mockedFlowEngineUtils.when(() -> FlowExecutionEngineUtils.handleClientException(any(), anyString()))
                .thenReturn(new org.wso2.carbon.identity.flow.execution.engine.exception.FlowEngineClientException(
                        "60001", "Invalid user input", "POLICY consent"));

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_USER_ERROR);
    }

    @Test
    public void testProcessUserConsentWithBlankRejectedPurposeUuidReturnsUserError() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUserWithConsents(USERNAME,
                Collections.emptyList(), Collections.singletonList(""), "POLICY");

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        mockedFrameworkUtils.when(FrameworkUtils::isConsentV2APIEnabled).thenReturn(true);

        PrivilegedCarbonContext carbonContext = mock(PrivilegedCarbonContext.class);
        mockedPrivilegedCarbonContext.when(PrivilegedCarbonContext::getThreadLocalCarbonContext)
                .thenReturn(carbonContext);

        ConsentManager consentManager = mock(ConsentManager.class);
        setupUserStoreManagerMocksWithConsentManager(consentManager);

        PIICategory piiCategory = new PIICategory("POLICY", null, false, "POLICY");
        mockedConsentReceiptUtils.when(() -> ConsentReceiptUtils.getDefaultPiiCategory(eq("POLICY"),
                eq(consentManager))).thenReturn(piiCategory);

        mockedFlowEngineUtils.when(() -> FlowExecutionEngineUtils.handleClientException(any(), anyString()))
                .thenReturn(new org.wso2.carbon.identity.flow.execution.engine.exception.FlowEngineClientException(
                        "60001", "Invalid user input", "POLICY consent"));

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_USER_ERROR);
    }

    @Test
    public void testProcessUserConsentAddConsentFailureReturnsError() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUserWithConsents(USERNAME,
                Collections.singletonList("purpose-uuid-1"), Collections.emptyList(), "POLICY");

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        mockedFrameworkUtils.when(FrameworkUtils::isConsentV2APIEnabled).thenReturn(true);

        PrivilegedCarbonContext carbonContext = mock(PrivilegedCarbonContext.class);
        mockedPrivilegedCarbonContext.when(PrivilegedCarbonContext::getThreadLocalCarbonContext)
                .thenReturn(carbonContext);

        ConsentManager consentManager = mock(ConsentManager.class);
        setupUserStoreManagerMocksWithConsentManager(consentManager);

        PIICategory piiCategory = new PIICategory("POLICY", null, false, "POLICY");
        ReceiptInput receiptInput = mock(ReceiptInput.class);

        mockedConsentReceiptUtils.when(() -> ConsentReceiptUtils.getDefaultPiiCategory(eq("POLICY"),
                eq(consentManager))).thenReturn(piiCategory);
        mockedConsentReceiptUtils.when(() -> ConsentReceiptUtils.buildReceiptInput(
                anyString(), anyString(), anyString(), any(), eq(false), any(), any(), anyString(),
                any(), eq(consentManager))).thenReturn(receiptInput);

        doThrow(new ConsentManagementException("Consent DB error", "60001"))
                .when(consentManager).addConsent(any(ReceiptInput.class));

        mockedFlowEngineUtils.when(() -> FlowExecutionEngineUtils.handleServerException(
                any(org.wso2.carbon.identity.flow.execution.engine.Constants.ErrorMessages.class),
                any(Throwable.class), any(String.class), any(String.class)))
                .thenCallRealMethod();

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_ERROR);
    }

    @Test
    public void testProcessUserConsentWithNoUserConsents() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        // Use a real FlowUser with an empty consent list.
        FlowUser flowUser = new FlowUser();
        flowUser.setUsername(USERNAME);
        Map<String, char[]> credentials = new HashMap<>();
        credentials.put(PASSWORD_KEY, PASSWORD.toCharArray());
        flowUser.setUserCredentials(credentials);
        flowUser.addClaim(USERNAME_CLAIM_URI, USERNAME);

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        mockedFrameworkUtils.when(FrameworkUtils::isConsentV2APIEnabled).thenReturn(true);

        PrivilegedCarbonContext carbonContext = mock(PrivilegedCarbonContext.class);
        mockedPrivilegedCarbonContext.when(PrivilegedCarbonContext::getThreadLocalCarbonContext)
                .thenReturn(carbonContext);

        ConsentManager consentManager = mock(ConsentManager.class);
        setupUserStoreManagerMocksWithConsentManager(consentManager);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(consentManager, org.mockito.Mockito.never()).addConsent(any(ReceiptInput.class));
    }

    @Test
    public void testProcessUserConsentCombinesDefaultAndAttributePiiCategories() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUserWithAcceptedConsentAndAttributes(USERNAME,
                Collections.singletonList("attr-uuid-1"), "PROFILE");

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        mockedFrameworkUtils.when(FrameworkUtils::isConsentV2APIEnabled).thenReturn(true);

        PrivilegedCarbonContext carbonContext = mock(PrivilegedCarbonContext.class);
        mockedPrivilegedCarbonContext.when(PrivilegedCarbonContext::getThreadLocalCarbonContext)
                .thenReturn(carbonContext);

        PIICategory defaultPiiCategory = new PIICategory("default-uuid", "Default", false, "Default Category");
        PIICategory attrPiiCategory = new PIICategory("attr-uuid-1", "Attribute", false, "Attribute Category");
        ReceiptInput receiptInput = mock(ReceiptInput.class);

        ConsentManager consentManager = mock(ConsentManager.class);
        IdentityRecoveryServiceDataHolder dataHolder = setupUserStoreManagerMocksWithConsentManager(consentManager);

        mockedConsentReceiptUtils.when(() -> ConsentReceiptUtils.getDefaultPiiCategory(eq("PROFILE"),
                eq(consentManager))).thenReturn(defaultPiiCategory);
        when(consentManager.getPIICategoryByUuid("attr-uuid-1")).thenReturn(attrPiiCategory);
        mockedConsentReceiptUtils.when(() -> ConsentReceiptUtils.buildReceiptInput(
                anyString(), anyString(), anyString(), any(), eq(false), any(), any(), anyString(),
                any(), eq(consentManager))).thenReturn(receiptInput);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(consentManager).addConsent(receiptInput);
    }

    @Test
    public void testProcessUserConsentRejectedUsesOnlyDefaultCategory() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUserWithRejectedConsentAndAttributes(USERNAME,
                Collections.singletonList("attr-uuid-1"), "PROFILE");

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        mockedFrameworkUtils.when(FrameworkUtils::isConsentV2APIEnabled).thenReturn(true);

        PrivilegedCarbonContext carbonContext = mock(PrivilegedCarbonContext.class);
        mockedPrivilegedCarbonContext.when(PrivilegedCarbonContext::getThreadLocalCarbonContext)
                .thenReturn(carbonContext);

        PIICategory defaultPiiCategory = new PIICategory("default-uuid", "Default", false, "Default Category");
        ReceiptInput receiptInput = mock(ReceiptInput.class);

        ConsentManager consentManager = mock(ConsentManager.class);
        setupUserStoreManagerMocksWithConsentManager(consentManager);

        mockedConsentReceiptUtils.when(() -> ConsentReceiptUtils.getDefaultPiiCategory(eq("PROFILE"),
                eq(consentManager))).thenReturn(defaultPiiCategory);
        mockedConsentReceiptUtils.when(() -> ConsentReceiptUtils.buildReceiptInput(
                anyString(), anyString(), anyString(), any(), eq(true), any(), any(), anyString(),
                any(), eq(consentManager))).thenReturn(receiptInput);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(consentManager).addConsent(receiptInput);
    }

    @Test
    public void testProcessUserConsentEmptyAttributesUsesOnlyDefaultCategory() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUserWithAcceptedConsentAndAttributes(USERNAME,
                Collections.emptyList(), "PROFILE");

        when(context.getFlowType()).thenReturn(REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        mockedFrameworkUtils.when(FrameworkUtils::isConsentV2APIEnabled).thenReturn(true);

        PrivilegedCarbonContext carbonContext = mock(PrivilegedCarbonContext.class);
        mockedPrivilegedCarbonContext.when(PrivilegedCarbonContext::getThreadLocalCarbonContext)
                .thenReturn(carbonContext);

        PIICategory defaultPiiCategory = new PIICategory("default-uuid", "Default", false, "Default Category");
        ReceiptInput receiptInput = mock(ReceiptInput.class);

        ConsentManager consentManager = mock(ConsentManager.class);
        setupUserStoreManagerMocksWithConsentManager(consentManager);

        mockedConsentReceiptUtils.when(() -> ConsentReceiptUtils.getDefaultPiiCategory(eq("PROFILE"),
                eq(consentManager))).thenReturn(defaultPiiCategory);
        mockedConsentReceiptUtils.when(() -> ConsentReceiptUtils.buildReceiptInput(
                anyString(), anyString(), anyString(), any(), eq(false), any(), any(), anyString(),
                any(), eq(consentManager))).thenReturn(receiptInput);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(consentManager).addConsent(receiptInput);
        verify(consentManager, never()).getPIICategoryByUuid(anyString());
    }

    @Test
    public void testExecutePasswordRecoveryUsesFlowUserCredential() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);
        // A flow extension configured after the password step may override the credential on the flow user.
        Map<String, char[]> overridden = new HashMap<>();
        overridden.put(PASSWORD_KEY, "OverriddenByExtension1!".toCharArray());
        when(flowUser.getUserCredentials()).thenReturn(overridden);

        when(context.getFlowType()).thenReturn(PASSWORD_RECOVERY.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();

        // Capture the credential value at call time, since the executor zeroes the array afterwards.
        StringBuilder capturedPassword = new StringBuilder();
        doAnswer(invocation -> {
            capturedPassword.append(new String((char[]) invocation.getArgument(1)));
            return null;
        }).when(userStoreManager).updateCredentialByAdmin(eq(USERNAME), any(char[].class));

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        assertEquals(capturedPassword.toString(), "OverriddenByExtension1!");
    }

    @Test
    public void testExecutePasswordRecoveryPreUpdatePasswordActionFailureReturnsFlowEngineErrorCode()
            throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);

        when(context.getFlowType()).thenReturn(PASSWORD_RECOVERY.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        UserActionExecutionClientException actionException = new UserActionExecutionClientException(
                "action-error-code", "Password policy violated", "The password does not meet the policy.");
        UserStoreClientException storeException = new UserStoreClientException(
                "Pre update password action failed",
                UserActionError.PRE_UPDATE_PASSWORD_ACTION_EXECUTION_FAILED, actionException);
        doThrow(storeException).when(userStoreManager).updateCredentialByAdmin(eq(USERNAME), any(char[].class));

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_USER_ERROR);
        // Recovery and ask-password flows retain the flow-engine error code, not the recovery executor code.
        assertEquals(response.getErrorCode(),
                Constants.ErrorMessages.ERROR_CODE_PRE_UPDATE_PASSWORD_ACTION_VALIDATION_FAILURE.getCode());
        assertNotNull(response.getErrorMessage());
    }

    @Test
    public void testExecuteAskPasswordUpdatesCredentialAndSetsUserId() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);

        when(context.getFlowType()).thenReturn("INVITED_USER_REGISTRATION");
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);
        when(context.getProperty(CONFIRMATION_CODE_INPUT)).thenReturn("valid-code");
        when(context.getProperty(RECOVERY_SCENARIO)).thenReturn("ASK_PASSWORD");

        User resolvedUser = new User();
        resolvedUser.setUserName(USERNAME);
        resolvedUser.setTenantDomain(TENANT_DOMAIN);
        resolvedUser.setUserStoreDomain(PRIMARY_DOMAIN);

        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();

        IdentityContext identityContext = mock(IdentityContext.class);
        when(identityContext.getCurrentFlow()).thenReturn(null);

        try (MockedStatic<Utils> mockedUtils = mockStatic(Utils.class);
             MockedStatic<IdentityContext> mockedIdentityContext = mockStatic(IdentityContext.class)) {

            mockedUtils.when(() -> Utils.resolveUserFromContext(context)).thenReturn(resolvedUser);
            mockedIdentityContext.when(IdentityContext::getThreadLocalIdentityContext).thenReturn(identityContext);

            ExecutorResponse response = executor.execute(context);

            assertEquals(response.getResult(), STATUS_COMPLETE);
            verify(userStoreManager).updateCredentialByAdmin(eq(USERNAME), any(char[].class));
            verify(flowUser).setUserId(USER_ID);
            verify(flowUser).setUserStoreDomain(PRIMARY_DOMAIN);
        }
    }

    @Test
    public void testExecuteInvitedUserRegistrationCreatesFederatedAssociations() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);
        Map<String, String> federatedAssociations = new HashMap<>();
        federatedAssociations.put("testIdP", "testSubjectId");
        when(flowUser.getFederatedAssociations()).thenReturn(federatedAssociations);
        when(flowUser.getUserStoreDomain()).thenReturn(PRIMARY_DOMAIN);

        when(context.getFlowType()).thenReturn(INVITED_USER_REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);
        when(context.getProperty(CONFIRMATION_CODE_INPUT)).thenReturn("valid-code");
        when(context.getProperty(RECOVERY_SCENARIO)).thenReturn("ASK_PASSWORD");

        User resolvedUser = new User();
        resolvedUser.setUserName(USERNAME);
        resolvedUser.setTenantDomain(TENANT_DOMAIN);
        resolvedUser.setUserStoreDomain(PRIMARY_DOMAIN);

        setupUserStoreManagerMocks();

        IdentityContext identityContext = mock(IdentityContext.class);
        when(identityContext.getCurrentFlow()).thenReturn(null);

        try (MockedStatic<Utils> mockedUtils = mockStatic(Utils.class);
             MockedStatic<IdentityContext> mockedIdentityContext = mockStatic(IdentityContext.class)) {

            mockedUtils.when(() -> Utils.resolveUserFromContext(context)).thenReturn(resolvedUser);
            mockedIdentityContext.when(IdentityContext::getThreadLocalIdentityContext).thenReturn(identityContext);

            ExecutorResponse response = executor.execute(context);

            assertEquals(response.getResult(), STATUS_COMPLETE);
            ArgumentCaptor<User> localUserCaptor = ArgumentCaptor.forClass(User.class);
            verify(federatedAssociationManager).createFederatedAssociation(localUserCaptor.capture(),
                    eq("testIdP"), eq("testSubjectId"));
            User localUser = localUserCaptor.getValue();
            // The association is keyed on the domain-free username plus the user store domain.
            assertEquals(localUser.getUserName(), USERNAME);
            assertEquals(localUser.getUserStoreDomain(), PRIMARY_DOMAIN);
            assertEquals(localUser.getTenantDomain(), TENANT_DOMAIN);
        }
    }

    @Test
    public void testExecuteInvitedUserRegistrationWithoutFederatedAssociations() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);

        when(context.getFlowType()).thenReturn(INVITED_USER_REGISTRATION.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);
        when(context.getProperty(CONFIRMATION_CODE_INPUT)).thenReturn("valid-code");
        when(context.getProperty(RECOVERY_SCENARIO)).thenReturn("ASK_PASSWORD");

        User resolvedUser = new User();
        resolvedUser.setUserName(USERNAME);
        resolvedUser.setTenantDomain(TENANT_DOMAIN);
        resolvedUser.setUserStoreDomain(PRIMARY_DOMAIN);

        setupUserStoreManagerMocks();

        IdentityContext identityContext = mock(IdentityContext.class);
        when(identityContext.getCurrentFlow()).thenReturn(null);

        try (MockedStatic<Utils> mockedUtils = mockStatic(Utils.class);
             MockedStatic<IdentityContext> mockedIdentityContext = mockStatic(IdentityContext.class)) {

            mockedUtils.when(() -> Utils.resolveUserFromContext(context)).thenReturn(resolvedUser);
            mockedIdentityContext.when(IdentityContext::getThreadLocalIdentityContext).thenReturn(identityContext);

            ExecutorResponse response = executor.execute(context);

            assertEquals(response.getResult(), STATUS_COMPLETE);
            verify(federatedAssociationManager, never()).createFederatedAssociation(any(User.class), anyString(),
                    anyString());
        }
    }

    @Test
    public void testExecutePasswordRecoveryDoesNotCreateFederatedAssociations() throws Exception {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);
        Map<String, String> federatedAssociations = new HashMap<>();
        federatedAssociations.put("testIdP", "testSubjectId");
        when(flowUser.getFederatedAssociations()).thenReturn(federatedAssociations);
        when(flowUser.getUserStoreDomain()).thenReturn(PRIMARY_DOMAIN);

        when(context.getFlowType()).thenReturn(PASSWORD_RECOVERY.getType());
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);

        setupUserStoreManagerMocks();

        IdentityContext identityContext = mock(IdentityContext.class);
        when(identityContext.getCurrentFlow()).thenReturn(null);

        try (MockedStatic<IdentityContext> mockedIdentityContext = mockStatic(IdentityContext.class)) {

            mockedIdentityContext.when(IdentityContext::getThreadLocalIdentityContext).thenReturn(identityContext);

            ExecutorResponse response = executor.execute(context);

            assertEquals(response.getResult(), STATUS_COMPLETE);
            // Associations are only persisted for the invited user registration flow.
            verify(federatedAssociationManager, never()).createFederatedAssociation(any(User.class), anyString(),
                    anyString());
        }
    }

    @Test
    public void testExecuteProfileUpdateWithPreUpdateProfileActionDisabled() throws Exception {

        FlowExecutionContext context = buildContextWithUpdatedClaim(PROFILE_UPDATE.getType(), GIVEN_NAME_CLAIM, "John");
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        ActionExecutorService actionExecutorService = setupPreUpdateProfileActionMocks(false);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(actionExecutorService, never()).execute(any(ActionType.class), any(FlowContext.class), anyString());
        verify(userStoreManager).setUserClaimValues(eq(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME),
                eq(Collections.singletonMap(GIVEN_NAME_CLAIM, "John")), isNull());
    }

    @Test
    public void testExecuteProfileUpdateWithPreUpdateProfileActionSuccess() throws Exception {

        FlowExecutionContext context = buildContextWithUpdatedClaim(PROFILE_UPDATE.getType(), GIVEN_NAME_CLAIM, "John");
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        ActionExecutorService actionExecutorService = setupPreUpdateProfileActionMocks(true);
        when(actionExecutorService.execute(eq(ActionType.PRE_UPDATE_PROFILE), any(FlowContext.class),
                eq(TENANT_DOMAIN))).thenReturn(new SuccessStatus.Builder().build());

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        UserActionRequestDTO userActionRequestDTO = capturePreUpdateProfileActionRequest(actionExecutorService);
        assertEquals(userActionRequestDTO.getUserId(), USER_ID);
        assertEquals(userActionRequestDTO.getClaims().get(GIVEN_NAME_CLAIM), "John");
        verify(userStoreManager).setUserClaimValues(eq(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME),
                eq(Collections.singletonMap(GIVEN_NAME_CLAIM, "John")), isNull());
    }

    @Test
    public void testExecuteProfileUpdateWithPreUpdateProfileActionFailure() throws Exception {

        FlowExecutionContext context = buildContextWithUpdatedClaim(PROFILE_UPDATE.getType(), GIVEN_NAME_CLAIM, "John");
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        ActionExecutorService actionExecutorService = setupPreUpdateProfileActionMocks(true);
        when(actionExecutorService.execute(eq(ActionType.PRE_UPDATE_PROFILE), any(FlowContext.class),
                eq(TENANT_DOMAIN))).thenReturn(new FailedStatus(
                new Failure("invalid_name", "The given name is not allowed.")));

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_USER_ERROR);
        assertEquals(response.getErrorCode(), ERROR_CODE_PRE_UPDATE_PROFILE_ACTION_VALIDATION_FAILURE.getCode());
        assertEquals(response.getErrorMessage(), "invalid_name");
        assertEquals(response.getErrorDescription(), "The given name is not allowed.");
        verify(userStoreManager, never()).setUserClaimValues(anyString(), any(), any());
    }

    @Test
    public void testExecuteProfileUpdateWithPreUpdateProfileActionError() throws Exception {

        FlowExecutionContext context = buildContextWithUpdatedClaim(PROFILE_UPDATE.getType(), GIVEN_NAME_CLAIM, "John");
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        ActionExecutorService actionExecutorService = setupPreUpdateProfileActionMocks(true);
        when(actionExecutorService.execute(eq(ActionType.PRE_UPDATE_PROFILE), any(FlowContext.class),
                eq(TENANT_DOMAIN))).thenReturn(new ErrorStatus(
                new Error("server_error", "The action endpoint failed.")));

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_ERROR);
        assertEquals(response.getErrorCode(), ERROR_CODE_USER_PROFILE_UPDATE_FAILURE.getCode());
        verify(userStoreManager, never()).setUserClaimValues(anyString(), any(), any());
    }

    @Test
    public void testExecuteProfileUpdateClaimSaveFailureReturnsProfileUpdateError() throws Exception {

        FlowExecutionContext context = buildContextWithUpdatedClaim(PROFILE_UPDATE.getType(), GIVEN_NAME_CLAIM, "John");
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        setupPreUpdateProfileActionMocks(false);
        doThrow(new UserStoreException("Claim update failed")).when(userStoreManager)
                .setUserClaimValues(anyString(), any(), any());

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_ERROR);
        assertEquals(response.getErrorCode(), ERROR_CODE_USER_PROFILE_UPDATE_FAILURE.getCode());
    }

    @Test
    public void testExecutePasswordRecoveryClaimSaveFailureReturnsOnboardError() throws Exception {

        FlowExecutionContext context = buildContextWithUpdatedClaim(PASSWORD_RECOVERY.getType(), GIVEN_NAME_CLAIM,
                "John");
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        doThrow(new UserStoreException("Claim update failed")).when(userStoreManager)
                .setUserClaimValues(anyString(), any(), any());

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_ERROR);
        assertEquals(response.getErrorCode(), ERROR_CODE_USER_ONBOARD_FAILURE.getCode());
    }

    @Test
    public void testExecuteProfileUpdateSendsMultiValuedClaimAsArray() throws Exception {

        String emailAddressesClaim = WSO2_CLAIM_DIALECT + "emailAddresses";
        FlowExecutionContext context = buildContextWithUpdatedClaim(PROFILE_UPDATE.getType(), emailAddressesClaim,
                "john@example.com,doe@example.com");
        setupUserStoreManagerMocks();
        ActionExecutorService actionExecutorService = setupPreUpdateProfileActionMocks(true);
        when(actionExecutorService.execute(eq(ActionType.PRE_UPDATE_PROFILE), any(FlowContext.class),
                eq(TENANT_DOMAIN))).thenReturn(new SuccessStatus.Builder().build());
        ClaimMetadataManagementService claimMetadataManagementService =
                IdentityRecoveryServiceDataHolder.getInstance().getClaimMetadataManagementService();
        when(claimMetadataManagementService.getLocalClaim(emailAddressesClaim, TENANT_DOMAIN)).thenReturn(
                Optional.of(new LocalClaim(emailAddressesClaim, new ArrayList<>(),
                        Collections.singletonMap(ClaimConstants.MULTI_VALUED_PROPERTY, "true"))));
        mockedFrameworkUtils.when(FrameworkUtils::getMultiAttributeSeparator).thenReturn(",");

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        UserActionRequestDTO userActionRequestDTO = capturePreUpdateProfileActionRequest(actionExecutorService);
        assertEquals((String[]) userActionRequestDTO.getClaims().get(emailAddressesClaim),
                new String[]{"john@example.com", "doe@example.com"});
    }

    @Test
    public void testExecuteProfileUpdateWithoutUpdatedClaimsSkipsPreUpdateProfileAction() throws Exception {

        FlowExecutionContext context = buildContextWithUpdatedClaim(PROFILE_UPDATE.getType(), GIVEN_NAME_CLAIM, "John");
        when(context.getFlowUser().getUpdatedClaimUris()).thenReturn(Collections.emptySet());
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        ActionExecutorService actionExecutorService = setupPreUpdateProfileActionMocks(true);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(actionExecutorService, never()).execute(any(ActionType.class), any(FlowContext.class), anyString());
        verify(userStoreManager, never()).setUserClaimValues(anyString(), any(), any());
    }

    @Test
    public void testExecuteProfileUpdateSkipsBlankClaims() throws Exception {

        Map<String, String> updatedClaims = new HashMap<>();
        updatedClaims.put(GIVEN_NAME_CLAIM, "John");
        updatedClaims.put(EMAIL_ADDRESS_CLAIM, "");
        updatedClaims.put(MOBILE_NUMBER_CLAIM, " ");
        FlowExecutionContext context = buildContextWithUpdatedClaims(PROFILE_UPDATE.getType(), updatedClaims);
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        setupPreUpdateProfileActionMocks(false);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(userStoreManager).setUserClaimValues(eq(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME),
                eq(Collections.singletonMap(GIVEN_NAME_CLAIM, "John")), isNull());
    }

    @Test
    public void testExecuteProfileUpdateWithOnlyBlankClaimsSkipsClaimUpdate() throws Exception {

        FlowExecutionContext context = buildContextWithUpdatedClaim(PROFILE_UPDATE.getType(), GIVEN_NAME_CLAIM, "");
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        ActionExecutorService actionExecutorService = setupPreUpdateProfileActionMocks(true);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(actionExecutorService, never()).execute(any(ActionType.class), any(FlowContext.class), anyString());
        verify(userStoreManager, never()).setUserClaimValues(anyString(), any(), any());
    }

    @Test
    public void testExecuteProfileUpdateWithPasswordUpdatesPassword() throws Exception {

        FlowExecutionContext context = buildContextWithUpdatedClaim(PROFILE_UPDATE.getType(), GIVEN_NAME_CLAIM, "John");
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        setupPreUpdateProfileActionMocks(false);
        IdentityEventService identityEventService =
                IdentityRecoveryServiceDataHolder.getInstance().getIdentityEventService();

        IdentityContext identityContext = mock(IdentityContext.class);
        when(identityContext.getCurrentFlow()).thenReturn(new Flow.Builder()
                .name(Flow.Name.PROFILE_UPDATE)
                .initiatingPersona(Flow.InitiatingPersona.USER)
                .build());

        try (MockedStatic<IdentityContext> mockedIdentityContext = mockStatic(IdentityContext.class)) {
            mockedIdentityContext.when(IdentityContext::getThreadLocalIdentityContext).thenReturn(identityContext);

            ExecutorResponse response = executor.execute(context);

            assertEquals(response.getResult(), STATUS_COMPLETE);
            verify(userStoreManager).updateCredentialByAdmin(eq(USERNAME), any(char[].class));
            verify(userStoreManager).setUserClaimValues(
                    eq(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME),
                    eq(Collections.singletonMap(GIVEN_NAME_CLAIM, "John")), isNull());

            ArgumentCaptor<Flow> flowCaptor = ArgumentCaptor.forClass(Flow.class);
            verify(identityContext).enterFlow(flowCaptor.capture());
            assertEquals(flowCaptor.getValue().getName(), Flow.Name.CREDENTIAL_UPDATE);
            assertEquals(flowCaptor.getValue().getInitiatingPersona(), Flow.InitiatingPersona.USER);
            assertEquals(flowCaptor.getValue().getCredentialType(), Flow.CredentialType.PASSWORD);
            verify(identityContext).exitFlow();

            ArgumentCaptor<Event> eventCaptor = ArgumentCaptor.forClass(Event.class);
            verify(identityEventService).handleEvent(eventCaptor.capture());
            Event event = eventCaptor.getValue();
            assertEquals(event.getEventName(), IdentityEventConstants.Event.POST_ADD_NEW_PASSWORD);
            assertEquals(event.getEventProperties().get(IdentityEventConstants.EventProperty.USER_NAME), USERNAME);
            assertEquals(event.getEventProperties().get(IdentityEventConstants.EventProperty.USER_STORE_DOMAIN),
                    PRIMARY_DOMAIN);
            assertEquals(event.getEventProperties().get(IdentityEventConstants.EventProperty.TENANT_DOMAIN),
                    TENANT_DOMAIN);
        }
    }

    @Test
    public void testExecuteProfileUpdateWithoutPasswordSkipsPasswordUpdate() throws Exception {

        FlowExecutionContext context = buildContextWithUpdatedClaim(PROFILE_UPDATE.getType(), GIVEN_NAME_CLAIM, "John");
        context.getFlowUser().getUserCredentials().clear();
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        setupPreUpdateProfileActionMocks(false);
        IdentityEventService identityEventService =
                IdentityRecoveryServiceDataHolder.getInstance().getIdentityEventService();

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(userStoreManager, never()).updateCredentialByAdmin(anyString(), any());
        verify(identityEventService, never()).handleEvent(any(Event.class));
        verify(userStoreManager).setUserClaimValues(eq(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME),
                eq(Collections.singletonMap(GIVEN_NAME_CLAIM, "John")), isNull());
    }

    @Test
    public void testExecuteProfileUpdateSavesOtpVerifiedEmailAsVerified() throws Exception {

        Map<String, String> updatedClaims = new HashMap<>();
        updatedClaims.put(EMAIL_ADDRESS_CLAIM, "new@example.com");
        updatedClaims.put(EMAIL_VERIFIED_CLAIM, "true");
        updatedClaims.put(VERIFIED_EMAIL_ADDRESSES_CLAIM, "new@example.com");
        FlowExecutionContext context = buildContextWithUpdatedClaims(PROFILE_UPDATE.getType(), updatedClaims);
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        setupPreUpdateProfileActionMocks(false);

        try (MockedStatic<Utils> mockedUtils = mockStatic(Utils.class)) {
            ExecutorResponse response = executor.execute(context);

            assertEquals(response.getResult(), STATUS_COMPLETE);
            Map<String, String> savedClaims = new HashMap<>();
            savedClaims.put(EMAIL_ADDRESS_CLAIM, "new@example.com");
            savedClaims.put(EMAIL_VERIFIED_CLAIM, "true");
            savedClaims.put(VERIFIED_EMAIL_ADDRESSES_CLAIM, "new@example.com");
            verify(userStoreManager).setUserClaimValues(
                    eq(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME), eq(savedClaims), isNull());
            mockedUtils.verify(() -> Utils.setThreadLocalToSkipSendingEmailVerificationOnUpdate(
                    IdentityRecoveryConstants.SkipEmailVerificationOnUpdateStates.SKIP_ON_EMAIL_OTP_FLOW.toString()));
            mockedUtils.verify(Utils::unsetThreadLocalToSkipSendingEmailVerificationOnUpdate);
        }
    }

    @Test
    public void testExecuteProfileUpdateDropsEmailVerifiedForEmailNotVerifiedByOtp() throws Exception {

        Map<String, String> updatedClaims = new HashMap<>();
        updatedClaims.put(EMAIL_ADDRESS_CLAIM, "new@example.com");
        updatedClaims.put(EMAIL_VERIFIED_CLAIM, "true");
        updatedClaims.put(VERIFIED_EMAIL_ADDRESSES_CLAIM, "old@example.com");
        FlowExecutionContext context = buildContextWithUpdatedClaims(PROFILE_UPDATE.getType(), updatedClaims);
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        setupPreUpdateProfileActionMocks(false);

        try (MockedStatic<Utils> mockedUtils = mockStatic(Utils.class)) {
            ExecutorResponse response = executor.execute(context);

            assertEquals(response.getResult(), STATUS_COMPLETE);
            Map<String, String> savedClaims = new HashMap<>();
            savedClaims.put(EMAIL_ADDRESS_CLAIM, "new@example.com");
            savedClaims.put(VERIFIED_EMAIL_ADDRESSES_CLAIM, "old@example.com");
            verify(userStoreManager).setUserClaimValues(
                    eq(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME), eq(savedClaims), isNull());
            mockedUtils.verify(() -> Utils.setThreadLocalToSkipSendingEmailVerificationOnUpdate(anyString()),
                    never());
        }
    }

    @Test
    public void testExecuteProfileUpdateKeepsOtpVerifiedClaimsWhenEmailNotUpdated() throws Exception {

        Map<String, String> updatedClaims = new HashMap<>();
        updatedClaims.put(EMAIL_VERIFIED_CLAIM, "true");
        updatedClaims.put(VERIFIED_EMAIL_ADDRESSES_CLAIM, "current@example.com");
        FlowExecutionContext context = buildContextWithUpdatedClaims(PROFILE_UPDATE.getType(), updatedClaims);
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        setupPreUpdateProfileActionMocks(false);

        try (MockedStatic<Utils> mockedUtils = mockStatic(Utils.class)) {
            ExecutorResponse response = executor.execute(context);

            assertEquals(response.getResult(), STATUS_COMPLETE);
            verify(userStoreManager).setUserClaimValues(
                    eq(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME), eq(updatedClaims), isNull());
            mockedUtils.verify(() -> Utils.setThreadLocalToSkipSendingEmailVerificationOnUpdate(anyString()),
                    never());
        }
    }

    @Test
    public void testExecuteProfileUpdateSavesOtpVerifiedMobileAsVerified() throws Exception {

        Map<String, String> updatedClaims = new HashMap<>();
        updatedClaims.put(MOBILE_NUMBER_CLAIM, "+94771234567");
        updatedClaims.put(VERIFIED_MOBILE_NUMBERS_CLAIM, "+94771234567");
        FlowExecutionContext context = buildContextWithUpdatedClaims(PROFILE_UPDATE.getType(), updatedClaims);
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        setupPreUpdateProfileActionMocks(false);

        try (MockedStatic<Utils> mockedUtils = mockStatic(Utils.class)) {
            ExecutorResponse response = executor.execute(context);

            assertEquals(response.getResult(), STATUS_COMPLETE);
            Map<String, String> savedClaims = new HashMap<>();
            savedClaims.put(MOBILE_NUMBER_CLAIM, "+94771234567");
            savedClaims.put(MOBILE_VERIFIED_CLAIM, "true");
            savedClaims.put(VERIFIED_MOBILE_NUMBERS_CLAIM, "+94771234567");
            verify(userStoreManager).setUserClaimValues(
                    eq(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME), eq(savedClaims), isNull());
            mockedUtils.verify(() -> Utils.setThreadLocalToSkipSendingSmsOtpVerificationOnUpdate(
                    IdentityRecoveryConstants.SkipMobileNumberVerificationOnUpdateStates.SKIP_ON_SMS_OTP_FLOW
                            .toString()));
            mockedUtils.verify(Utils::unsetThreadLocalToSkipSendingSmsOtpVerificationOnUpdate);
        }
    }

    @Test
    public void testExecuteProfileUpdatePublishesProfileUpdateEvent() throws Exception {

        String lastNameClaim = WSO2_CLAIM_DIALECT + "lastname";
        Map<String, String> updatedClaims = new HashMap<>();
        updatedClaims.put(GIVEN_NAME_CLAIM, "John");
        updatedClaims.put(lastNameClaim, "Doe");
        FlowExecutionContext context = buildContextWithUpdatedClaims(PROFILE_UPDATE.getType(), updatedClaims);
        context.getFlowUser().getUserCredentials().clear();
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        setupPreUpdateProfileActionMocks(false);
        IdentityEventService identityEventService = mock(IdentityEventService.class);
        when(IdentityRecoveryServiceDataHolder.getInstance().getIdentityEventService())
                .thenReturn(identityEventService);
        when(userStoreManager.getUserClaimValues(anyString(), any(String[].class), isNull()))
                .thenReturn(Collections.singletonMap(GIVEN_NAME_CLAIM, "Jane"), updatedClaims);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        ArgumentCaptor<Event> eventCaptor = ArgumentCaptor.forClass(Event.class);
        verify(identityEventService).handleEvent(eventCaptor.capture());
        Event event = eventCaptor.getValue();
        assertEquals(event.getEventName(), IdentityEventConstants.Event.POST_USER_PROFILE_UPDATE);
        assertEquals(event.getEventProperties().get(IdentityEventConstants.EventProperty.USER_ID), USER_ID);
        assertEquals(event.getEventProperties().get(IdentityEventConstants.EventProperty.USER_CLAIMS_ADDED),
                Collections.singletonMap(lastNameClaim, "Doe"));
        assertEquals(event.getEventProperties().get(IdentityEventConstants.EventProperty.USER_CLAIMS_MODIFIED),
                Collections.singletonMap(GIVEN_NAME_CLAIM, "John"));
        assertEquals(event.getEventProperties().get(IdentityEventConstants.EventProperty.TENANT_DOMAIN),
                TENANT_DOMAIN);
    }

    @Test
    public void testExecuteProfileUpdatePublishesEmailVerifiedForOtpVerifiedEmail() throws Exception {

        Map<String, String> updatedClaims = new HashMap<>();
        updatedClaims.put(EMAIL_ADDRESS_CLAIM, "new@example.com");
        updatedClaims.put(EMAIL_VERIFIED_CLAIM, "true");
        updatedClaims.put(VERIFIED_EMAIL_ADDRESSES_CLAIM, "new@example.com");
        FlowExecutionContext context = buildContextWithUpdatedClaims(PROFILE_UPDATE.getType(), updatedClaims);
        context.getFlowUser().getUserCredentials().clear();
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        setupPreUpdateProfileActionMocks(false);
        IdentityEventService identityEventService = mock(IdentityEventService.class);
        when(IdentityRecoveryServiceDataHolder.getInstance().getIdentityEventService())
                .thenReturn(identityEventService);
        Map<String, String> existingClaims = new HashMap<>();
        existingClaims.put(EMAIL_ADDRESS_CLAIM, "old@example.com");
        existingClaims.put(EMAIL_VERIFIED_CLAIM, "true");
        existingClaims.put(VERIFIED_EMAIL_ADDRESSES_CLAIM, "old@example.com");
        when(userStoreManager.getUserClaimValues(anyString(), any(String[].class), isNull()))
                .thenReturn(existingClaims, updatedClaims);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        ArgumentCaptor<Event> eventCaptor = ArgumentCaptor.forClass(Event.class);
        verify(identityEventService).handleEvent(eventCaptor.capture());
        Event event = eventCaptor.getValue();
        assertEquals(event.getEventProperties().get(IdentityEventConstants.EventProperty.USER_CLAIMS_ADDED),
                Collections.emptyMap());
        assertEquals(event.getEventProperties().get(IdentityEventConstants.EventProperty.USER_CLAIMS_MODIFIED),
                updatedClaims);
    }

    @Test
    public void testExecuteProfileUpdateWithUnchangedClaimsSkipsProfileUpdateEvent() throws Exception {

        FlowExecutionContext context = buildContextWithUpdatedClaim(PROFILE_UPDATE.getType(), GIVEN_NAME_CLAIM, "John");
        context.getFlowUser().getUserCredentials().clear();
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        setupPreUpdateProfileActionMocks(false);
        IdentityEventService identityEventService = mock(IdentityEventService.class);
        when(IdentityRecoveryServiceDataHolder.getInstance().getIdentityEventService())
                .thenReturn(identityEventService);
        when(userStoreManager.getUserClaimValues(anyString(), any(String[].class), isNull()))
                .thenReturn(Collections.singletonMap(GIVEN_NAME_CLAIM, "John"));

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(identityEventService, never()).handleEvent(any(Event.class));
    }

    @Test
    public void testExecuteProfileUpdateCompletesWhenProfileUpdateEventFails() throws Exception {

        FlowExecutionContext context = buildContextWithUpdatedClaim(PROFILE_UPDATE.getType(), GIVEN_NAME_CLAIM, "John");
        AbstractUserStoreManager userStoreManager = setupUserStoreManagerMocks();
        setupPreUpdateProfileActionMocks(false);
        IdentityEventService identityEventService = mock(IdentityEventService.class);
        when(IdentityRecoveryServiceDataHolder.getInstance().getIdentityEventService())
                .thenReturn(identityEventService);
        when(userStoreManager.getUserClaimValues(anyString(), any(String[].class), isNull()))
                .thenReturn(Collections.singletonMap(GIVEN_NAME_CLAIM, "Jane"),
                        Collections.singletonMap(GIVEN_NAME_CLAIM, "John"));
        doThrow(new IdentityEventException("Event publishing failed")).when(identityEventService)
                .handleEvent(any(Event.class));

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
    }

    @DataProvider(name = "nonProfileUpdateFlowTypes")
    public Object[][] nonProfileUpdateFlowTypes() {

        return new Object[][]{
                {REGISTRATION.getType()},
                {PASSWORD_RECOVERY.getType()}
        };
    }

    @Test(dataProvider = "nonProfileUpdateFlowTypes")
    public void testExecuteNonProfileUpdateFlowSkipsPreUpdateProfileAction(String flowType) throws Exception {

        FlowExecutionContext context = buildContextWithUpdatedClaim(flowType, GIVEN_NAME_CLAIM, "John");
        setupUserStoreManagerMocks();
        ActionExecutorService actionExecutorService = setupPreUpdateProfileActionMocks(true);

        ExecutorResponse response = executor.execute(context);

        assertEquals(response.getResult(), STATUS_COMPLETE);
        verify(actionExecutorService, never()).execute(any(ActionType.class), any(FlowContext.class), anyString());
    }

    @Test
    public void testExecuteInvitedUserRegistrationSkipsPreUpdateProfileAction() throws Exception {

        FlowExecutionContext context = buildContextWithUpdatedClaim(INVITED_USER_REGISTRATION.getType(),
                GIVEN_NAME_CLAIM, "John");
        when(context.getProperty(CONFIRMATION_CODE_INPUT)).thenReturn("valid-code");
        when(context.getProperty(RECOVERY_SCENARIO)).thenReturn("ASK_PASSWORD");

        User resolvedUser = new User();
        resolvedUser.setUserName(USERNAME);
        resolvedUser.setTenantDomain(TENANT_DOMAIN);
        resolvedUser.setUserStoreDomain(PRIMARY_DOMAIN);

        setupUserStoreManagerMocks();
        ActionExecutorService actionExecutorService = setupPreUpdateProfileActionMocks(true);

        IdentityContext identityContext = mock(IdentityContext.class);
        when(identityContext.getCurrentFlow()).thenReturn(null);

        try (MockedStatic<Utils> mockedUtils = mockStatic(Utils.class);
             MockedStatic<IdentityContext> mockedIdentityContext = mockStatic(IdentityContext.class)) {

            mockedUtils.when(() -> Utils.resolveUserFromContext(context)).thenReturn(resolvedUser);
            mockedIdentityContext.when(IdentityContext::getThreadLocalIdentityContext).thenReturn(identityContext);

            ExecutorResponse response = executor.execute(context);

            assertEquals(response.getResult(), STATUS_COMPLETE);
            verify(actionExecutorService, never()).execute(any(ActionType.class), any(FlowContext.class),
                    anyString());
        }
    }

    private FlowUser createTestFlowUser(String username) {

        FlowUser flowUser = mock(FlowUser.class);
        Map<String, String> claims = new HashMap<>();
        claims.put(USERNAME_CLAIM_URI, USERNAME);
        Map<String, char[]> credentials = new HashMap<>();
        credentials.put(PASSWORD_KEY, PASSWORD.toCharArray());
        Map<String, String> federatedAssociations = new HashMap<>();

        when(flowUser.getUsername()).thenReturn(username);
        when(flowUser.getClaims()).thenReturn(claims);
        when(flowUser.getClaim(USERNAME_CLAIM_URI)).thenReturn(USERNAME);
        when(flowUser.getClaim(EMAIL_ADDRESS_CLAIM)).thenReturn(null);
        when(flowUser.getUserCredentials()).thenReturn(credentials);
        when(flowUser.getFederatedAssociations()).thenReturn(federatedAssociations);

        return flowUser;
    }

    private FlowUser createTestFlowUserWithConsents(String username, List<String> accepted, List<String> rejected,
                                                    String purposeType) {

        FlowUser flowUser = mock(FlowUser.class);
        Map<String, String> claims = new HashMap<>();
        claims.put(USERNAME_CLAIM_URI, USERNAME);
        Map<String, char[]> credentials = new HashMap<>();
        credentials.put(PASSWORD_KEY, PASSWORD.toCharArray());

        List<FlowUser.UserConsent> consents = FlowUser.UserConsent.fromJson(
                buildConsentJson(purposeType, accepted, rejected));

        when(flowUser.getUsername()).thenReturn(username);
        when(flowUser.getClaims()).thenReturn(claims);
        when(flowUser.getClaim(USERNAME_CLAIM_URI)).thenReturn(USERNAME);
        when(flowUser.getClaim(EMAIL_ADDRESS_CLAIM)).thenReturn(null);
        when(flowUser.getUserCredentials()).thenReturn(credentials);
        when(flowUser.getFederatedAssociations()).thenReturn(new HashMap<>());
        when(flowUser.getUserConsents()).thenReturn(consents);

        return flowUser;
    }

    private FlowUser createTestFlowUserWithAcceptedConsentAndAttributes(String username, List<String> attributes,
                                                                        String purposeType) {

        FlowUser flowUser = mock(FlowUser.class);
        Map<String, String> claims = new HashMap<>();
        claims.put(USERNAME_CLAIM_URI, USERNAME);
        Map<String, char[]> credentials = new HashMap<>();
        credentials.put(PASSWORD_KEY, PASSWORD.toCharArray());

        List<FlowUser.UserConsent> consents = FlowUser.UserConsent.fromJson(
                buildConsentJsonWithAttributes(purposeType, Collections.singletonList("purpose-uuid-1"),
                Collections.emptyList(), attributes));

        when(flowUser.getUsername()).thenReturn(username);
        when(flowUser.getClaims()).thenReturn(claims);
        when(flowUser.getClaim(USERNAME_CLAIM_URI)).thenReturn(USERNAME);
        when(flowUser.getClaim(EMAIL_ADDRESS_CLAIM)).thenReturn(null);
        when(flowUser.getUserCredentials()).thenReturn(credentials);
        when(flowUser.getFederatedAssociations()).thenReturn(new HashMap<>());
        when(flowUser.getUserConsents()).thenReturn(consents);

        return flowUser;
    }

    private FlowUser createTestFlowUserWithRejectedConsentAndAttributes(String username, List<String> attributes,
                                                                        String purposeType) {

        FlowUser flowUser = mock(FlowUser.class);
        Map<String, String> claims = new HashMap<>();
        claims.put(USERNAME_CLAIM_URI, USERNAME);
        Map<String, char[]> credentials = new HashMap<>();
        credentials.put(PASSWORD_KEY, PASSWORD.toCharArray());

        List<FlowUser.UserConsent> consents = FlowUser.UserConsent.fromJson(
                buildConsentJsonWithAttributes(purposeType, Collections.emptyList(),
                Collections.singletonList("purpose-uuid-2"), attributes));

        when(flowUser.getUsername()).thenReturn(username);
        when(flowUser.getClaims()).thenReturn(claims);
        when(flowUser.getClaim(USERNAME_CLAIM_URI)).thenReturn(USERNAME);
        when(flowUser.getClaim(EMAIL_ADDRESS_CLAIM)).thenReturn(null);
        when(flowUser.getUserCredentials()).thenReturn(credentials);
        when(flowUser.getFederatedAssociations()).thenReturn(new HashMap<>());
        when(flowUser.getUserConsents()).thenReturn(consents);

        return flowUser;
    }

    private String buildConsentJsonWithAttributes(String purposeType, List<String> accepted, List<String> rejected,
                                                   List<String> attributes) {

        StringBuilder json = new StringBuilder("{\"").append(purposeType).append("\":{\"purposes\":[");
        boolean first = true;
        for (String id : accepted) {
            if (!first) json.append(",");
            json.append("{\"id\":\"").append(id).append("\",\"accepted\":true");
            if (!attributes.isEmpty()) {
                json.append(",\"attributes\":[");
                for (int i = 0; i < attributes.size(); i++) {
                    if (i > 0) json.append(",");
                    json.append("\"").append(attributes.get(i)).append("\"");
                }
                json.append("]");
            }
            json.append("}");
            first = false;
        }
        for (String id : rejected) {
            if (!first) json.append(",");
            json.append("{\"id\":\"").append(id).append("\",\"accepted\":false");
            if (!attributes.isEmpty()) {
                json.append(",\"attributes\":[");
                for (int i = 0; i < attributes.size(); i++) {
                    if (i > 0) json.append(",");
                    json.append("\"").append(attributes.get(i)).append("\"");
                }
                json.append("]");
            }
            json.append("}");
            first = false;
        }
        json.append("]}}");
        return json.toString();
    }

    private String buildConsentJson(String purposeType, List<String> accepted, List<String> rejected) {

        StringBuilder json = new StringBuilder("{\"").append(purposeType).append("\":{\"purposes\":[");
        boolean first = true;
        for (String id : accepted) {
            if (!first) json.append(",");
            json.append("{\"id\":\"").append(id).append("\",\"accepted\":true}");
            first = false;
        }
        for (String id : rejected) {
            if (!first) json.append(",");
            json.append("{\"id\":\"").append(id).append("\",\"accepted\":false}");
            first = false;
        }
        json.append("]}}");
        return json.toString();
    }

    private IdentityRecoveryServiceDataHolder setupUserStoreManagerMocksWithConsentManager(
            ConsentManager consentManager) throws Exception {

        IdentityRecoveryServiceDataHolder dataHolder = mock(IdentityRecoveryServiceDataHolder.class);
        RealmService realmService = mock(RealmService.class);
        UserRealm userRealm = mock(UserRealm.class);
        AbstractUserStoreManager userStoreManager = mock(AbstractUserStoreManager.class);

        mockedDataHolder.when(IdentityRecoveryServiceDataHolder::getInstance).thenReturn(dataHolder);
        when(dataHolder.getRealmService()).thenReturn(realmService);
        when(dataHolder.getApplicationManagementService()).thenReturn(applicationManagementService);
        when(dataHolder.getConsentManager()).thenReturn(consentManager);
        when(dataHolder.getFederatedAssociationManager()).thenReturn(mock(FederatedAssociationManager.class));

        ApplicationBasicInfo myAccount = new ApplicationBasicInfo();
        myAccount.setUuid("my-app-uuid");
        myAccount.setApplicationName("My Account");
        myAccount.setAccessUrl("https://myaccount.com");
        when(applicationManagementService.getApplicationBasicInfoByName(eq("My Account"),
                anyString())).thenReturn(myAccount);

        when(realmService.getTenantUserRealm(anyInt())).thenReturn(userRealm);
        when(userRealm.getUserStoreManager()).thenReturn(userStoreManager);
        when(userStoreManager.getUserIDFromUserName(anyString())).thenReturn(USER_ID);

        mockedIdentityTenantUtil.when(() -> IdentityTenantUtil.getTenantId(TENANT_DOMAIN)).thenReturn(TENANT_ID);
        mockedIdentityUtil.when(IdentityUtil::getPrimaryDomainName).thenReturn(PRIMARY_DOMAIN);
        mockedIdentityUtil.when(() -> IdentityUtil.addDomainToName(anyString(), anyString()))
                .thenReturn(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME);
        mockedUserCoreUtil.when(() -> UserCoreUtil.addDomainToName(anyString(), anyString()))
                .thenReturn(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME);

        return dataHolder;
    }

    private FlowExecutionContext buildContextWithProvisionedUser() {

        FlowExecutionContext context = new FlowExecutionContext();
        context.setTenantDomain(TENANT_DOMAIN);
        context.setContextIdentifier(CONTEXT_ID);
        context.setFlowType(REGISTRATION.getType());
        context.getFlowUser().setUserStoreDomain(PRIMARY_DOMAIN);
        context.getFlowUser().setUserId(USER_ID);
        context.setProperty("provisionedUserId", USER_ID);
        return context;
    }

    private FlowExecutionContext buildContextWithUpdatedClaim(String flowType, String claimUri, String claimValue) {

        return buildContextWithUpdatedClaims(flowType, Collections.singletonMap(claimUri, claimValue));
    }

    private FlowExecutionContext buildContextWithUpdatedClaims(String flowType, Map<String, String> updatedClaims) {

        FlowExecutionContext context = mock(FlowExecutionContext.class);
        FlowUser flowUser = createTestFlowUser(USERNAME);
        flowUser.getClaims().putAll(updatedClaims);
        when(flowUser.getUpdatedClaimUris()).thenReturn(updatedClaims.keySet());
        when(flowUser.getUserId()).thenReturn(USER_ID);

        when(context.getFlowType()).thenReturn(flowType);
        when(context.getFlowUser()).thenReturn(flowUser);
        when(context.getUserInputData()).thenReturn(new HashMap<>());
        when(context.getTenantDomain()).thenReturn(TENANT_DOMAIN);
        when(context.getContextIdentifier()).thenReturn(CONTEXT_ID);
        when(context.getProperty("isUsernamePatternValidationSkipped")).thenReturn(null);
        return context;
    }

    private ActionExecutorService setupPreUpdateProfileActionMocks(boolean executionEnabled) throws Exception {

        IdentityRecoveryServiceDataHolder dataHolder = IdentityRecoveryServiceDataHolder.getInstance();
        ActionExecutorService actionExecutorService = mock(ActionExecutorService.class);
        ClaimMetadataManagementService claimMetadataManagementService = mock(ClaimMetadataManagementService.class);
        when(dataHolder.getActionExecutorService()).thenReturn(actionExecutorService);
        when(dataHolder.getClaimMetadataManagementService()).thenReturn(claimMetadataManagementService);
        when(actionExecutorService.isExecutionEnabled(ActionType.PRE_UPDATE_PROFILE)).thenReturn(executionEnabled);
        when(claimMetadataManagementService.getLocalClaim(anyString(), anyString()))
                .thenAnswer(invocation -> Optional.of(new LocalClaim(invocation.getArgument(0))));
        return actionExecutorService;
    }

    private UserActionRequestDTO capturePreUpdateProfileActionRequest(ActionExecutorService actionExecutorService)
            throws Exception {

        ArgumentCaptor<FlowContext> flowContextCaptor = ArgumentCaptor.forClass(FlowContext.class);
        verify(actionExecutorService).execute(eq(ActionType.PRE_UPDATE_PROFILE), flowContextCaptor.capture(),
                eq(TENANT_DOMAIN));
        return flowContextCaptor.getValue().getValue(UserActionContext.USER_ACTION_CONTEXT_REFERENCE_KEY,
                UserActionContext.class).getUserActionRequestDTO();
    }

    private AbstractUserStoreManager setupUserStoreManagerMocks() throws Exception {

        IdentityRecoveryServiceDataHolder dataHolder = mock(IdentityRecoveryServiceDataHolder.class);
        RealmService realmService = mock(RealmService.class);
        UserRealm userRealm = mock(UserRealm.class);
        AbstractUserStoreManager userStoreManager = mock(AbstractUserStoreManager.class);

        mockedDataHolder.when(IdentityRecoveryServiceDataHolder::getInstance).thenReturn(dataHolder);
        when(dataHolder.getRealmService()).thenReturn(realmService);
        when(dataHolder.getApplicationManagementService()).thenReturn(applicationManagementService);

        ApplicationBasicInfo testApp = new ApplicationBasicInfo();
        testApp.setUuid("app-uuid-001");
        testApp.setApplicationName("testApp");
        testApp.setAccessUrl("https://myapp.com");

        ApplicationBasicInfo myAccount = new ApplicationBasicInfo();
        myAccount.setUuid("my-app-uuid");
        myAccount.setApplicationName("My Account");
        myAccount.setAccessUrl("https://myaccount.com");

        when(applicationManagementService.getApplicationBasicInfoByName(eq("My Account"),
                anyString())).thenReturn(myAccount);
        when(applicationManagementService.getApplicationBasicInfoByResourceId(eq("app-uuid-001"),
                anyString())).thenReturn(
                testApp);
        when(dataHolder.getFederatedAssociationManager()).thenReturn(federatedAssociationManager);
        when(realmService.getTenantUserRealm(anyInt())).thenReturn(userRealm);
        when(userRealm.getUserStoreManager()).thenReturn(userStoreManager);
        when(userStoreManager.getUserIDFromUserName(anyString())).thenReturn(USER_ID);

        mockedIdentityTenantUtil.when(() -> IdentityTenantUtil.getTenantId(TENANT_DOMAIN)).thenReturn(TENANT_ID);
        mockedIdentityUtil.when(IdentityUtil::getPrimaryDomainName).thenReturn(PRIMARY_DOMAIN);
        mockedIdentityUtil.when(() -> IdentityUtil.addDomainToName(anyString(), anyString()))
                .thenReturn(PRIMARY_DOMAIN + UserCoreConstants.DOMAIN_SEPARATOR + USERNAME);
        mockedUserCoreUtil.when(() -> UserCoreUtil.removeDomainFromName(anyString())).thenReturn(USERNAME);
        when(dataHolder.getIdentityEventService()).thenReturn(mock(IdentityEventService.class));

        return userStoreManager;
    }
}
