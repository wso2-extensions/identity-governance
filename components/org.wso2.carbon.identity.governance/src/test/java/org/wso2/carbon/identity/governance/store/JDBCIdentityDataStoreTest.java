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

package org.wso2.carbon.identity.governance.store;

import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.testng.annotations.AfterClass;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.BeforeClass;
import org.testng.annotations.BeforeMethod;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;
import org.wso2.carbon.context.CarbonContext;
import org.wso2.carbon.identity.core.util.IdentityDatabaseUtil;
import org.wso2.carbon.identity.core.util.IdentityTenantUtil;
import org.wso2.carbon.identity.core.util.IdentityUtil;
import org.wso2.carbon.identity.governance.internal.cache.IdentityDataStoreCache;
import org.wso2.carbon.identity.governance.internal.IdentityMgtServiceDataHolder;
import org.wso2.carbon.identity.governance.model.UserIdentityClaim;
import org.wso2.carbon.identity.governance.service.IdentityDataStoreService;
import org.wso2.carbon.identity.governance.service.IdentityDataStoreServiceImpl;
import org.wso2.carbon.identity.governance.store.Utils.TestUtils;
import org.wso2.carbon.user.api.RealmConfiguration;
import org.wso2.carbon.user.core.NotImplementedException;
import org.wso2.carbon.user.core.UserRealm;
import org.wso2.carbon.user.core.UserStoreException;
import org.wso2.carbon.user.core.UserStoreManager;
import org.wso2.carbon.user.core.common.AbstractUserStoreManager;
import org.wso2.carbon.user.core.model.Condition;
import org.wso2.carbon.user.core.model.ExpressionCondition;
import org.wso2.carbon.user.core.model.ExpressionOperation;
import org.wso2.carbon.user.core.model.SqlBuilder;
import org.wso2.carbon.user.core.service.RealmService;
import org.wso2.carbon.user.core.util.UserCoreUtil;
import org.wso2.carbon.utils.dbcreator.DatabaseCreator;

import java.lang.reflect.Method;
import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.testng.Assert.assertFalse;
import static org.testng.Assert.assertEquals;
import static org.testng.Assert.assertTrue;

public class JDBCIdentityDataStoreTest {

    private static final int TENANT_ID = 3;
    private static final String IDENTITY_DATA_STORE_TYPE = "org.wso2.carbon.identity." +
            "governance.store.JDBCIdentityDataStore";
    private static final String CLAIM_URI = "http://wso2.org/claims/identity/lastLogonTime";
    private static final String CLAIM_VALUE_1 = "1680000000000";
    private static final String CLAIM_VALUE_2 = "1673000000000";
    private static final String CLAIM_VALUE_3 = "1673481600000";
    private static final String CLAIM_VALUE_4 = "1674518400000";
    private static final String ACCOUNT_STATE_CLAIM_URI = "http://wso2.org/claims/identity/accountState";
    private static final String ACCOUNT_STATE_CLAIM_VALUE = "DISABLED";
    private static final String EMAIL_VERIFIED_CLAIM = "http://wso2.org/claims/identity/emailVerified";
    private static final String USER_6_USERNAME = "DEFAULT/sampleUser6@xmail.com";
    private static final int MAX_USER_LIST_LENGTH = 100;
    private static final int USERS_BEYOND_MAX_USER_LIST_LENGTH = 150;

    private MockedStatic<IdentityDatabaseUtil> mockedIdentityDatabaseUtils;
    private MockedStatic<IdentityTenantUtil> mockedIdentityTenantUtil;
    private MockedStatic<CarbonContext> mockedCarbonContext;
    private MockedStatic<IdentityUtil> mockedIdentityUtil;
    private MockedStatic<UserCoreUtil> mockedUserCoreUtil;
    private MockedStatic<DatabaseCreator> mockedDatabaseCreator;

    private UserStoreManager userStoreManager;
    IdentityDataStoreService identityDataStoreService;
    private JDBCIdentityDataStore jdbcIdentityDataStore;
    private RealmConfiguration realmConfiguration;
    private AbstractUserStoreManager realmUserStoreManager;
    private RealmService defaultRealmService;

    @BeforeClass
    public static void setUpClass() throws Exception {

        TestUtils.initiateH2Base();
        TestUtils.mockDataSource();
    }

    @BeforeMethod
    public void setUp() throws Exception {

        setupIdentityDatabaseUtilMocks();
        setupDatabaseCreatorMocks();
        setupIdentityTenantUtilMocks();
        setupIdentityUtilMocks();
        setupCarbonContextMocks();
        setupUserCoreUtilMocks();

        identityDataStoreService = spy(new IdentityDataStoreServiceImpl());
        jdbcIdentityDataStore = new JDBCIdentityDataStore();
    }

    private void setupIdentityDatabaseUtilMocks() {

        mockedIdentityDatabaseUtils = Mockito.mockStatic(IdentityDatabaseUtil.class);

        mockedIdentityDatabaseUtils.when(() -> IdentityDatabaseUtil.getDBConnection(anyBoolean()))
                .thenAnswer(invocation -> TestUtils.getConnection());
        mockedIdentityDatabaseUtils.when(IdentityDatabaseUtil::getDBConnection)
                .thenAnswer(invocation -> TestUtils.getConnection());
        mockedIdentityDatabaseUtils.when(() -> IdentityDatabaseUtil.commitTransaction(any(Connection.class)))
                .thenAnswer(invocation -> null);
        mockedIdentityDatabaseUtils.when(() -> IdentityDatabaseUtil.rollbackTransaction(any(Connection.class)))
                .thenAnswer(invocation -> null);
        mockedIdentityDatabaseUtils.when(() -> IdentityDatabaseUtil.closeConnection(any(Connection.class)))
                .thenAnswer(invocation -> null);
        mockedIdentityDatabaseUtils.when(() -> IdentityDatabaseUtil.closeStatement(any()))
                .thenAnswer(invocation -> null);
        mockedIdentityDatabaseUtils.when(() -> IdentityDatabaseUtil.closeResultSet(any()))
                .thenAnswer(invocation -> null);
    }

    private void setupIdentityTenantUtilMocks() {

        mockedIdentityTenantUtil = Mockito.mockStatic(IdentityTenantUtil.class);
        mockedIdentityTenantUtil.when(() -> IdentityTenantUtil.getTenantId(anyString()))
                .thenReturn(TENANT_ID);
    }

    private void setupCarbonContextMocks() throws Exception {

        UserRealm userRealm = mock(UserRealm.class);
        userStoreManager = mock(UserStoreManager.class);

        mockedCarbonContext = Mockito.mockStatic(CarbonContext.class);
        CarbonContext carbonContext = mock(CarbonContext.class);
        mockedCarbonContext.when(CarbonContext::getThreadLocalCarbonContext).thenReturn(carbonContext);
        mockedCarbonContext.when(carbonContext::getUserRealm).thenReturn(userRealm);
        mockedCarbonContext.when(userRealm::getUserStoreManager).thenReturn(userStoreManager);
        mockedCarbonContext.when(() ->
                userStoreManager.getSecondaryUserStoreManager(anyString())).thenReturn(userStoreManager);

        RealmService realmService = mock(RealmService.class);
        when(realmService.getTenantUserRealm(anyInt())).thenReturn(userRealm);
        defaultRealmService = IdentityMgtServiceDataHolder.getInstance().getRealmService();
        IdentityMgtServiceDataHolder.getInstance().setRealmService(realmService);
    }

    private void setupIdentityUtilMocks() {

        mockedIdentityUtil = Mockito.mockStatic(IdentityUtil.class);
        mockedIdentityUtil.when(() -> IdentityUtil.getProperty(anyString())).thenReturn
                (IDENTITY_DATA_STORE_TYPE);
    }

    private void setupUserCoreUtilMocks() throws UserStoreException {

        realmConfiguration = mock(RealmConfiguration.class);
        mockedUserCoreUtil = Mockito.mockStatic(UserCoreUtil.class);
        when(userStoreManager.getRealmConfiguration()).thenReturn(realmConfiguration);
        when(userStoreManager.getTenantId()).thenReturn(3);
        mockedUserCoreUtil
                .when(() -> UserCoreUtil.getDomainName(realmConfiguration))
                .thenReturn("DEFAULT");
        mockedUserCoreUtil.when(() -> UserCoreUtil.addDomainToName(any(), any())).thenCallRealMethod();
        
        // All the available users in the user store.
        String[] allUsernames = {
                "DEFAULT/sampleUser1@xmail.com",
                "DEFAULT/sampleUser2@xmail.com",
                "DEFAULT/sampleUser3@xmail.com",
                "DEFAULT/sampleUser4@xmail.com",
                "DEFAULT/sampleUser5@xmail.com",
                USER_6_USERNAME // This user exists in user store but not in identity store.
        };
        when(userStoreManager.listUsers(anyString(), any(Integer.class))).thenReturn(allUsernames);
    }

    private void setupDatabaseCreatorMocks() {

        mockedDatabaseCreator = Mockito.mockStatic(DatabaseCreator.class);
        mockedDatabaseCreator.when(() -> DatabaseCreator.getDatabaseType(any(Connection.class)))
                .thenReturn("h2");
    }

    @AfterMethod
    public void tearDown() throws Exception {

        mockedIdentityDatabaseUtils.close();
        mockedIdentityTenantUtil.close();
        mockedCarbonContext.close();
        mockedIdentityUtil.close();
        mockedUserCoreUtil.close();
        mockedDatabaseCreator.close();
        IdentityMgtServiceDataHolder.getInstance().setRealmService(defaultRealmService);
    }

    @AfterClass
    public static void tearDownClass() throws Exception {

        TestUtils.closeH2Base();
    }

    @DataProvider
    Object[][] testDataForNestedLessThan() {
        return new Object[][] {
                { true, 3 },
                { false, 2 }
        };
    }

    @DataProvider
    Object[][] testDataForNestedBetween() {
        return new Object[][] {
                { true, 2 },
                { false, 2 }
        };
    }

    @Test(dataProvider = "testDataForNestedLessThan")
    public void testGetUserNamesLessThanClaimWithNestedClaim(boolean isIncluded, int expected) throws Exception {

        List<String> userNames =
                identityDataStoreService.getUserNamesLessThanClaimWithNestedClaim(CLAIM_URI, CLAIM_VALUE_1,
                        ACCOUNT_STATE_CLAIM_URI, ACCOUNT_STATE_CLAIM_VALUE, TENANT_ID, isIncluded);

        assertEquals(userNames.size(), expected);
    }

    @Test(dataProvider = "testDataForNestedBetween")
    public void testGetUserNamesBetweenGivenClaimsWithNestedClaim(boolean isIncluded, int expected) throws Exception {

        List<String> userNames =
                identityDataStoreService.getUserNamesBetweenGivenClaimsWithNestedClaim(CLAIM_URI, CLAIM_VALUE_2,
                        CLAIM_VALUE_1, ACCOUNT_STATE_CLAIM_URI, ACCOUNT_STATE_CLAIM_VALUE, TENANT_ID, isIncluded);

        assertEquals(userNames.size(), expected);
    }

    @DataProvider
    Object[][] testDataForListUsersNamesWithNE() {
        return new Object[][]{
                {EMAIL_VERIFIED_CLAIM, "true", 5},
                {ACCOUNT_STATE_CLAIM_URI, ACCOUNT_STATE_CLAIM_VALUE, 3}
        };
    }

    @Test(description = "Test getUserNamesByClaimURINotEqualValue which retrieves usernames where the claim URI " +
            "value is not equal to the given value.", dataProvider = "testDataForListUsersNamesWithNE")
    public void testGetUserNamesByClaimURINotEqualValue(String claimUri, String claimValue, int expected)
            throws Exception {

        List<String> result = jdbcIdentityDataStore
                .getUserNamesByClaimURINotEqualValue(null, claimUri, claimValue, userStoreManager);

        // Verify the results.
        assertEquals(result.size(), expected);
        verifyUserStoreOnlyUserIncluded(result);
    }

    @DataProvider
    Object[][] testDataForListPaginatedUsersNamesWithSingleNE() {
        return new Object[][]{
                {ACCOUNT_STATE_CLAIM_URI, ACCOUNT_STATE_CLAIM_VALUE, "DEFAULT", 10, 1, 3},
                {EMAIL_VERIFIED_CLAIM, "true", "DEFAULT", 10, 1, 5}
        };
    }

    @Test(description = "Test listPaginatedUsersNames with NE (Not Equal) operation for filtering users.",
            dataProvider = "testDataForListPaginatedUsersNamesWithSingleNE")
    public void testListPaginatedUsersNamesWithSingleNECondition(String claimUri, String claimValue, String domain,
                                                                 int limit, int offset, int expectedCount)
            throws Exception {

        ExpressionCondition neCondition = new ExpressionCondition(
                ExpressionOperation.NE.toString(), claimUri, claimValue);
        List<ExpressionCondition> conditions = Collections.singletonList(neCondition);

        List<String> filteredUserNames = new ArrayList<>();

        List<String> result = jdbcIdentityDataStore.listPaginatedUsersNames(
                conditions, filteredUserNames, domain, userStoreManager, limit, offset);

        // Verify the results.
        assertEquals(result.size(), expectedCount,
                "Expected " + expectedCount + " users for NE operation on claim: " + claimUri);
        verifyUserStoreOnlyUserIncluded(result);
    }

    @DataProvider
    Object[][] testDataForListPaginatedUsersNamesWithMultipleNE() {
        return new Object[][]{
                {10, 1, 3},
                {1, 1, 1} // Test with pagination.
        };
    }

    @Test(description = "Test listPaginatedUsersNames with multiple NE operations for filtering users without " +
            "DISABLED state AND without emailVerified true.",
            dataProvider = "testDataForListPaginatedUsersNamesWithMultipleNE")
    public void testListPaginatedUsersNamesWithMultipleNEConditions(int limit, int offset, int expectedCount)
            throws Exception {

        List<ExpressionCondition> conditions = new ArrayList<>();

        // Add NE condition for accountState.
        conditions.add(new ExpressionCondition(
                ExpressionOperation.NE.toString(), ACCOUNT_STATE_CLAIM_URI, ACCOUNT_STATE_CLAIM_VALUE));
        // Add NE condition for emailVerified.
        conditions.add(new ExpressionCondition(
                ExpressionOperation.NE.toString(), EMAIL_VERIFIED_CLAIM, "true"));


        List<String> filteredUserNames = new ArrayList<>();
        List<String> result = jdbcIdentityDataStore.listPaginatedUsersNames(
                conditions, filteredUserNames, "DEFAULT", userStoreManager, limit, offset);

        // Verify the results.
        assertEquals(result.size(), expectedCount,
                "Expected " + expectedCount + " users for multiple NE operations");
    }

    @Test(description = "Test listPaginatedUsersNames with mixed operations (EQ and NE) for filtering users with" +
            "DISABLED state AND without emailVerified true.")
    public void testListPaginatedUsersNamesWithMixedOperatorConditions() throws Exception {

        List<ExpressionCondition> conditions = new ArrayList<>();

        // Add NE condition for accountState.
        conditions.add(new ExpressionCondition(
                ExpressionOperation.EQ.toString(), ACCOUNT_STATE_CLAIM_URI, ACCOUNT_STATE_CLAIM_VALUE));
        // Add NE condition for emailVerified.
        conditions.add(new ExpressionCondition(
                ExpressionOperation.NE.toString(), EMAIL_VERIFIED_CLAIM, "true"));


        List<String> filteredUserNames = new ArrayList<>();

        List<String> result = jdbcIdentityDataStore.listPaginatedUsersNames(
                conditions, filteredUserNames, "DEFAULT", userStoreManager, 10, 1);

        // Verify the results.
        assertEquals(result.size(), 2, "Expected 2 user for mixed operations with EQ and NE");
    }

    @Test(description = "Test listPaginatedUsersNames with NE operation and pagination parameters.")
    public void testListPaginatedUsersNamesWithNEConditionAndPagination() throws Exception {

        // Create ExpressionCondition with NE operation for accountState.
        ExpressionCondition neCondition = new ExpressionCondition(
                ExpressionOperation.NE.toString(), ACCOUNT_STATE_CLAIM_URI, ACCOUNT_STATE_CLAIM_VALUE);
        List<ExpressionCondition> conditions = Collections.singletonList(neCondition);

        List<String> filteredUserNames = new ArrayList<>();

        // Test with limit 1, offset 1.
        List<String> result1 = jdbcIdentityDataStore.listPaginatedUsersNames(
                conditions, filteredUserNames, "DEFAULT", userStoreManager, 1, 1);
        assertEquals(result1.size(), 1, "Should return 1 user with limit 1");

        // Test with limit 2, offset 1.
        filteredUserNames.clear();
        List<String> result2 = jdbcIdentityDataStore.listPaginatedUsersNames(
                conditions, filteredUserNames, "DEFAULT", userStoreManager, 2, 1);
        assertEquals(result2.size(), 2, "Should return 2 users with limit 2");

        // Test with limit 1, offset 2.
        filteredUserNames.clear();
        List<String> result3 = jdbcIdentityDataStore.listPaginatedUsersNames(
                conditions, filteredUserNames, "DEFAULT", userStoreManager, 1, 2);
        assertEquals(result3.size(), 1, "Should return 1 user with limit 1, offset 2");
    }

    @Test(description = "Test listPaginatedUsersNames with NE operation for non-existent claim values.")
    public void testListPaginatedUsersNamesWithNEConditionForNonExistentValues() throws Exception {

        ExpressionCondition neCondition = new ExpressionCondition(
                ExpressionOperation.NE.toString(), ACCOUNT_STATE_CLAIM_URI, "NON_EXISTENT_STATE");
        List<ExpressionCondition> conditions = Collections.singletonList(neCondition);

        List<String> filteredUserNames = new ArrayList<>();

        List<String> result = jdbcIdentityDataStore.listPaginatedUsersNames(
                conditions, filteredUserNames, "DEFAULT", userStoreManager, 10, 1);

        // Verify the results.
        assertEquals(result.size(), 6, "Should return all 6 users for NE operation with non-existent value");
    }

    @Test(description = "Test listPaginatedUsersNames with NE operation for non-existent claim URI.")
    public void testListPaginatedUsersNamesWithNEConditionForNonExistentClaimURI() throws Exception {

        ExpressionCondition neCondition = new ExpressionCondition(
                ExpressionOperation.NE.toString(), "http://wso2.org/claims/identity/nonExistentClaim", "anyValue");
        List<ExpressionCondition> conditions = Collections.singletonList(neCondition);

        List<String> filteredUserNames = new ArrayList<>();

        List<String> result = jdbcIdentityDataStore.listPaginatedUsersNames(
                conditions, filteredUserNames, "DEFAULT", userStoreManager, 10, 1);

        // Verify the results. Should return all 6 users since none have the non-existent claim URI.
        assertEquals(result.size(), 6, "Should return all 6 users for NE operation with non-existent claim URI");
    }

    @Test(description = "Test duplicate key range filtering combines the claim conditions correctly.")
    public void testListPaginatedUsersNamesWithDuplicateClaimKeyRangeFilters() throws Exception {

        List<ExpressionCondition> conditions = new ArrayList<>();
        conditions.add(new ExpressionCondition(ExpressionOperation.GE.toString(), CLAIM_URI, CLAIM_VALUE_3));
        conditions.add(new ExpressionCondition(ExpressionOperation.LE.toString(), CLAIM_URI, CLAIM_VALUE_4));

        List<String> filteredUserNames = new ArrayList<>();
        List<String> result = jdbcIdentityDataStore.listPaginatedUsersNames(
                conditions, filteredUserNames, "DEFAULT", userStoreManager, 10, 1);

        assertEquals(result.size(), 3, "Expected users with lastLogonTime within the given range.");
    }

    @Test(description = "Test SQL query generation avoids INTERSECT when duplicate-key claim filters are used.")
    public void testQueryGenerationWithDuplicateClaimKeyFiltersAvoidsIntersect() throws Exception {

        List<ExpressionCondition> conditions = new ArrayList<>();
        conditions.add(new ExpressionCondition(ExpressionOperation.GE.toString(), CLAIM_URI, CLAIM_VALUE_3));
        conditions.add(new ExpressionCondition(ExpressionOperation.LE.toString(), CLAIM_URI, CLAIM_VALUE_4));

        Method getQueryStringMethod = JDBCIdentityDataStore.class.getDeclaredMethod("getQueryString", List.class,
                int.class, int.class, String.class, int.class, String.class);
        getQueryStringMethod.setAccessible(true);
        SqlBuilder sqlBuilder = (SqlBuilder) getQueryStringMethod.invoke(jdbcIdentityDataStore, conditions, 10, 0,
                "DEFAULT", TENANT_ID, "h2");

        assertFalse(sqlBuilder.getQuery().contains("INTERSECT"),
                "Query should avoid INTERSECT for duplicate-key claim filters.");
    }

    @Test(description = "Test NE filtering lists every user of the domain with one conditional listing without a " +
            "limit.")
    public void testGetUserNamesByClaimURINotEqualValueBeyondMaxUserListLength() throws Exception {

        List<String> allUsernames = getUsernamesBeyondMaxUserListLength();
        RealmService previousRealmService = setUpUserStore(allUsernames);
        try {
            List<String> result = jdbcIdentityDataStore.getUserNamesByClaimURINotEqualValue(null,
                    ACCOUNT_STATE_CLAIM_URI, ACCOUNT_STATE_CLAIM_VALUE, userStoreManager);

            // 3 of the users have accountState DISABLED.
            assertEquals(result.size(), USERS_BEYOND_MAX_USER_LIST_LENGTH - 3);
            assertTrue(result.contains(allUsernames.get(allUsernames.size() - 1)),
                    "Result should include users listed after the first MaxUserNameListLength users.");
            verifyUserStoreOnlyUserIncluded(result);
            verify(realmUserStoreManager, times(1)).getUserList(any(Condition.class), eq("DEFAULT"), anyString(),
                    eq(Integer.MAX_VALUE), eq(0), any(), any());
        } finally {
            IdentityMgtServiceDataHolder.getInstance().setRealmService(previousRealmService);
        }
    }

    @Test(description = "Test paginated NE filtering returns the pages beyond MaxUserNameListLength.")
    public void testListPaginatedUsersNamesWithNEConditionBeyondMaxUserListLength() throws Exception {

        RealmService previousRealmService = setUpUserStore(getUsernamesBeyondMaxUserListLength());
        try {
            List<ExpressionCondition> conditions = Collections.singletonList(new ExpressionCondition(
                    ExpressionOperation.NE.toString(), ACCOUNT_STATE_CLAIM_URI, ACCOUNT_STATE_CLAIM_VALUE));

            List<String> result = jdbcIdentityDataStore.listPaginatedUsersNames(conditions, new ArrayList<>(),
                    "DEFAULT", userStoreManager, MAX_USER_LIST_LENGTH, MAX_USER_LIST_LENGTH + 1);

            assertEquals(result.size(), USERS_BEYOND_MAX_USER_LIST_LENGTH - 3 - MAX_USER_LIST_LENGTH,
                    "The second page should hold the users beyond MaxUserNameListLength.");
        } finally {
            IdentityMgtServiceDataHolder.getInstance().setRealmService(previousRealmService);
        }
    }

    @Test(description = "Test NE filtering falls back to listUsers when the conditional listing returns no users.")
    public void testGetUserNamesByClaimURINotEqualValueWithoutConditionalListing() throws Exception {

        RealmService previousRealmService = setUpUserStore(getUsernamesBeyondMaxUserListLength());
        try {
            when(realmUserStoreManager.getUserList(any(Condition.class), anyString(), anyString(), anyInt(),
                    anyInt(), any(), any())).thenReturn(new String[0]);

            List<String> result = jdbcIdentityDataStore.getUserNamesByClaimURINotEqualValue(null,
                    ACCOUNT_STATE_CLAIM_URI, ACCOUNT_STATE_CLAIM_VALUE, userStoreManager);

            assertEquals(result.size(), MAX_USER_LIST_LENGTH - 3);
        } finally {
            IdentityMgtServiceDataHolder.getInstance().setRealmService(previousRealmService);
        }
    }

    @Test(description = "Test NE filtering falls back to listUsers when the user store does not implement the " +
            "conditional listing.")
    public void testGetUserNamesByClaimURINotEqualValueWhenConditionalListingNotImplemented() throws Exception {

        RealmService previousRealmService = setUpUserStore(getUsernamesBeyondMaxUserListLength());
        try {
            when(realmUserStoreManager.getUserList(any(Condition.class), anyString(), anyString(), anyInt(),
                    anyInt(), any(), any())).thenThrow(new NotImplementedException("Not implemented."));

            List<String> result = jdbcIdentityDataStore.getUserNamesByClaimURINotEqualValue(null,
                    ACCOUNT_STATE_CLAIM_URI, ACCOUNT_STATE_CLAIM_VALUE, userStoreManager);

            assertEquals(result.size(), MAX_USER_LIST_LENGTH - 3);
        } finally {
            IdentityMgtServiceDataHolder.getInstance().setRealmService(previousRealmService);
        }
    }

    private List<String> getUsernamesBeyondMaxUserListLength() {

        List<String> usernames = new ArrayList<>();
        for (int i = 1; i <= 5; i++) {
            usernames.add("DEFAULT/sampleUser" + i + "@xmail.com");
        }
        usernames.add(USER_6_USERNAME);
        for (int i = usernames.size() + 1; i <= USERS_BEYOND_MAX_USER_LIST_LENGTH; i++) {
            usernames.add("DEFAULT/userStoreOnlyUser" + i + "@xmail.com");
        }
        return usernames;
    }

    /**
     * Mocks a user store holding the given users. Like the real user store, listUsers(filter, -1) returns only the
     * first MaxUserNameListLength users, while the realm's conditional listing returns all of them.
     *
     * @param usernames Domain-qualified usernames in the user store.
     * @return The realm service that was set before, to be restored by the caller.
     */
    private RealmService setUpUserStore(List<String> usernames) throws Exception {

        when(userStoreManager.listUsers(anyString(), any(Integer.class)))
                .thenReturn(usernames.subList(0, MAX_USER_LIST_LENGTH).toArray(new String[0]));

        // The user store returns usernames without the domain.
        String[] usernamesWithoutDomain = usernames.stream()
                .map(username -> username.substring(username.indexOf('/') + 1)).toArray(String[]::new);
        realmUserStoreManager = mock(AbstractUserStoreManager.class);
        when(realmUserStoreManager.getUserList(any(Condition.class), anyString(), anyString(), anyInt(), anyInt(),
                any(), any())).thenReturn(usernamesWithoutDomain);

        UserRealm userRealm = mock(UserRealm.class);
        when(userRealm.getUserStoreManager()).thenReturn(realmUserStoreManager);
        RealmService realmService = mock(RealmService.class);
        when(realmService.getTenantUserRealm(TENANT_ID)).thenReturn(userRealm);

        RealmService previousRealmService = IdentityMgtServiceDataHolder.getInstance().getRealmService();
        IdentityMgtServiceDataHolder.getInstance().setRealmService(realmService);
        return previousRealmService;
    }

    private void verifyUserStoreOnlyUserIncluded(List<String> usernames) {

        boolean containsUserStoreOnlyUser = usernames.stream()
                .anyMatch(username -> username.equals(USER_6_USERNAME));
        assertTrue(containsUserStoreOnlyUser,
                "Result should include sampleUser6 who exists in user store but not in identity store.");
    }

    @Test
    public void testStoreKeepsWholeWriteWhenAnotherRequestInsertsSameClaim() throws Exception {

        String userName = "DEFAULT/concurrentUser@xmail.com";
        String conflictingClaim = "http://wso2.org/claims/identity/accountConfirmedTime";
        String newClaim = "http://wso2.org/claims/identity/lastPasswordUpdateTime";
        String existingClaim = "http://wso2.org/claims/identity/failedLoginAttempts";
        insertUserData(userName, existingClaim, "1");

        Connection connection = spy(TestUtils.getConnection());
        connection.setAutoCommit(false);
        AtomicBoolean competingWriteDone = new AtomicBoolean();
        doAnswer(invocation -> {
            String query = invocation.getArgument(0);
            if (query.startsWith("INSERT") && competingWriteDone.compareAndSet(false, true)) {
                insertUserData(userName, conflictingClaim, CLAIM_VALUE_1);
            }
            return invocation.callRealMethod();
        }).when(connection).prepareStatement(anyString());
        mockedUserCoreUtil.when(() -> UserCoreUtil.removeDomainFromName(userName)).thenReturn(userName);
        mockedIdentityDatabaseUtils.reset();
        mockedIdentityDatabaseUtils.when(IdentityDatabaseUtil::getDBConnection).thenReturn(connection);
        mockedIdentityDatabaseUtils.when(() -> IdentityDatabaseUtil.commitTransaction(connection))
                .thenAnswer(invocation -> {
                    connection.commit();
                    return null;
                });
        mockedIdentityDatabaseUtils.when(() -> IdentityDatabaseUtil.rollbackTransaction(connection))
                .thenAnswer(invocation -> {
                    connection.rollback();
                    return null;
                });

        Map<String, String> claims = new HashMap<>();
        claims.put(conflictingClaim, CLAIM_VALUE_2);
        claims.put(newClaim, CLAIM_VALUE_3);
        claims.put(existingClaim, "2");

        try (MockedStatic<IdentityDataStoreCache> mockedCache = Mockito.mockStatic(IdentityDataStoreCache.class)) {
            mockedCache.when(IdentityDataStoreCache::getInstance).thenReturn(mock(IdentityDataStoreCache.class));
            new JDBCIdentityDataStore().store(new UserIdentityClaim(userName, claims), userStoreManager);

            Map<String, String> storedClaims = getStoredUserData(userName);
            assertEquals(storedClaims.get(conflictingClaim), CLAIM_VALUE_2);
            assertEquals(storedClaims.get(newClaim), CLAIM_VALUE_3);
            assertEquals(storedClaims.get(existingClaim), "2");
        } finally {
            connection.rollback();
            connection.close();
            deleteUserData(userName);
        }
    }

    private void insertUserData(String userName, String dataKey, String dataValue) throws SQLException {

        try (Connection connection = TestUtils.getConnection();
             PreparedStatement statement = connection.prepareStatement("INSERT INTO IDN_IDENTITY_USER_DATA " +
                     "(TENANT_ID, USER_NAME, DATA_KEY, DATA_VALUE) VALUES (?,?,?,?)")) {
            statement.setInt(1, TENANT_ID);
            statement.setString(2, userName);
            statement.setString(3, dataKey);
            statement.setString(4, dataValue);
            statement.executeUpdate();
        }
    }

    private Map<String, String> getStoredUserData(String userName) throws SQLException {

        Map<String, String> data = new HashMap<>();
        try (Connection connection = TestUtils.getConnection();
             PreparedStatement statement = connection.prepareStatement("SELECT DATA_KEY, DATA_VALUE FROM " +
                     "IDN_IDENTITY_USER_DATA WHERE TENANT_ID=? AND USER_NAME=?")) {
            statement.setInt(1, TENANT_ID);
            statement.setString(2, userName);
            try (ResultSet results = statement.executeQuery()) {
                while (results.next()) {
                    data.put(results.getString(1), results.getString(2));
                }
            }
        }
        return data;
    }

    private void deleteUserData(String userName) throws SQLException {

        try (Connection connection = TestUtils.getConnection();
             PreparedStatement statement = connection.prepareStatement("DELETE FROM IDN_IDENTITY_USER_DATA " +
                     "WHERE TENANT_ID=? AND USER_NAME=?")) {
            statement.setInt(1, TENANT_ID);
            statement.setString(2, userName);
            statement.executeUpdate();
        }
    }
}
