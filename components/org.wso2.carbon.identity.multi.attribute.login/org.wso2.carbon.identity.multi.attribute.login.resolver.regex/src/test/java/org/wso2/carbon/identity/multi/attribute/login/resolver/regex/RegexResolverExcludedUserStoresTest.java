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

package org.wso2.carbon.identity.multi.attribute.login.resolver.regex;

import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.BeforeMethod;
import org.testng.annotations.Test;
import org.wso2.carbon.identity.core.util.IdentityUtil;
import org.wso2.carbon.identity.multi.attribute.login.mgt.ResolvedUserResult;
import org.wso2.carbon.identity.multi.attribute.login.resolver.regex.internal.RegexResolverServiceDataHolder;
import org.wso2.carbon.user.api.Claim;
import org.wso2.carbon.user.core.UniqueIDUserStoreManager;
import org.wso2.carbon.user.core.UserRealm;
import org.wso2.carbon.user.core.claim.ClaimManager;
import org.wso2.carbon.user.core.common.User;
import org.wso2.carbon.user.core.service.RealmService;
import org.wso2.carbon.user.core.tenant.TenantManager;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.testng.Assert.assertEquals;
import static org.testng.Assert.assertNull;
import static org.testng.Assert.assertTrue;

/**
 * Tests resolving a login identifier that matches users in more than one user store.
 */
public class RegexResolverExcludedUserStoresTest {

    private static final String EMAIL_CLAIM_URI = "http://wso2.org/claims/emailaddress";
    private static final String EMAIL_CLAIM_REGEX = "^\\S+@\\S+$";
    private static final String LOGIN_IDENTIFIER = "alex@example.com";
    private static final String TENANT_DOMAIN = "example.com";
    private static final List<String> ALLOWED_ATTRIBUTES = Collections.singletonList(EMAIL_CLAIM_URI);

    private final RegexResolver regexResolver = new RegexResolver();
    private MockedStatic<RegexResolverServiceDataHolder> mockedDataHolder;
    private MockedStatic<IdentityUtil> mockedIdentityUtil;
    private UniqueIDUserStoreManager userStoreManager;

    @BeforeMethod
    public void setUp() throws Exception {

        mockedDataHolder = Mockito.mockStatic(RegexResolverServiceDataHolder.class);
        mockedIdentityUtil = Mockito.mockStatic(IdentityUtil.class);

        RegexResolverServiceDataHolder dataHolder = mock(RegexResolverServiceDataHolder.class);
        RealmService realmService = mock(RealmService.class);
        TenantManager tenantManager = mock(TenantManager.class);
        UserRealm userRealm = mock(UserRealm.class);
        ClaimManager claimManager = mock(ClaimManager.class);
        Claim emailClaim = mock(Claim.class);
        Claim usernameClaim = mock(Claim.class);
        userStoreManager = mock(UniqueIDUserStoreManager.class);

        mockedDataHolder.when(RegexResolverServiceDataHolder::getInstance).thenReturn(dataHolder);
        when(dataHolder.getRealmService()).thenReturn(realmService);
        when(realmService.getTenantManager()).thenReturn(tenantManager);
        when(tenantManager.getTenantId(TENANT_DOMAIN)).thenReturn(1);
        when(realmService.getTenantUserRealm(1)).thenReturn(userRealm);
        when(userRealm.getClaimManager()).thenReturn(claimManager);
        when(userRealm.getUserStoreManager()).thenReturn(userStoreManager);
        when(claimManager.getClaim(EMAIL_CLAIM_URI)).thenReturn(emailClaim);
        when(claimManager.getClaim("http://wso2.org/claims/username")).thenReturn(usernameClaim);
        when(usernameClaim.getClaimUri()).thenReturn("http://wso2.org/claims/username");
        when(emailClaim.getRegEx()).thenReturn(EMAIL_CLAIM_REGEX);
        when(emailClaim.getDisplayTag()).thenReturn("Email");
    }

    @AfterMethod
    public void tearDown() {

        mockedDataHolder.close();
        mockedIdentityUtil.close();
    }

    @Test
    public void testResolvesSecondaryUserWhenPrimaryUserHasSameEmail() throws Exception {

        excludeUserStores("PRIMARY");
        returnUsers(LOGIN_IDENTIFIER, user("p-1", "PRIMARY"), user("d-1", "DEFAULT"));

        ResolvedUserResult result = regexResolver.resolveUser(LOGIN_IDENTIFIER, ALLOWED_ATTRIBUTES, TENANT_DOMAIN);

        assertEquals(result.getResolvedStatus(), ResolvedUserResult.UserResolvedStatus.SUCCESS);
        assertEquals(result.getUser().getUserID(), "d-1");
        assertEquals(result.getUser().getUsername(), "DEFAULT/d-1");
    }

    @Test
    public void testFailsForPrimaryAndSecondaryUserWhenNoUserStoreExcluded() throws Exception {

        excludeUserStores();
        returnUsers(LOGIN_IDENTIFIER, user("p-1", "PRIMARY"), user("d-1", "DEFAULT"));

        ResolvedUserResult result = regexResolver.resolveUser(LOGIN_IDENTIFIER, ALLOWED_ATTRIBUTES, TENANT_DOMAIN);

        assertEquals(result.getResolvedStatus(), ResolvedUserResult.UserResolvedStatus.FAIL);
        assertTrue(result.getErrorMessage().contains("Found multiple users for"));
    }

    @Test
    public void testDoesNotResolveUserOfExcludedUserStore() throws Exception {

        excludeUserStores("PRIMARY");
        returnUsers(LOGIN_IDENTIFIER, user("p-1", "PRIMARY"));

        ResolvedUserResult result = regexResolver.resolveUser(LOGIN_IDENTIFIER, ALLOWED_ATTRIBUTES, TENANT_DOMAIN);

        assertEquals(result.getResolvedStatus(), ResolvedUserResult.UserResolvedStatus.FAIL);
    }

    @Test
    public void testResolvesPrimaryUserWhenNoUserStoreExcluded() throws Exception {

        excludeUserStores();
        returnUsers(LOGIN_IDENTIFIER, user("p-1", "PRIMARY"));

        ResolvedUserResult result = regexResolver.resolveUser(LOGIN_IDENTIFIER, ALLOWED_ATTRIBUTES, TENANT_DOMAIN);

        assertEquals(result.getResolvedStatus(), ResolvedUserResult.UserResolvedStatus.SUCCESS);
        assertEquals(result.getUser().getUserID(), "p-1");
    }

    @Test
    public void testFailsForMultipleSecondaryUsers() throws Exception {

        excludeUserStores("PRIMARY");
        returnUsers(LOGIN_IDENTIFIER, user("p-1", "PRIMARY"), user("d-1", "DEFAULT"), user("l-1", "LDAP"));

        ResolvedUserResult result = regexResolver.resolveUser(LOGIN_IDENTIFIER, ALLOWED_ATTRIBUTES, TENANT_DOMAIN);

        assertEquals(result.getResolvedStatus(), ResolvedUserResult.UserResolvedStatus.FAIL);
        assertTrue(result.getErrorMessage().contains("Found multiple users for"));
    }

    @Test
    public void testFailsForMultipleUsersOfExcludedUserStore() throws Exception {

        excludeUserStores("PRIMARY");
        returnUsers(LOGIN_IDENTIFIER, user("p-1", "PRIMARY"), user("p-2", "PRIMARY"));

        ResolvedUserResult result = regexResolver.resolveUser(LOGIN_IDENTIFIER, ALLOWED_ATTRIBUTES, TENANT_DOMAIN);

        assertEquals(result.getResolvedStatus(), ResolvedUserResult.UserResolvedStatus.FAIL);
    }

    @Test
    public void testResolvesDomainQualifiedIdentifierOfNonExcludedUserStore() throws Exception {

        excludeUserStores("PRIMARY");
        returnUsers("DEFAULT/" + LOGIN_IDENTIFIER, user("d-1", "DEFAULT"));

        ResolvedUserResult result = regexResolver.resolveUser("DEFAULT/" + LOGIN_IDENTIFIER, ALLOWED_ATTRIBUTES,
                TENANT_DOMAIN);

        assertEquals(result.getResolvedStatus(), ResolvedUserResult.UserResolvedStatus.SUCCESS);
        assertEquals(result.getUser().getUserID(), "d-1");
        assertNull(result.getErrorMessage());
    }

    @Test
    public void testResolvesUserWhenMultipleUserStoresExcluded() throws Exception {

        excludeUserStores("PRIMARY", "AGENT");
        returnUsers(LOGIN_IDENTIFIER, user("p-1", "PRIMARY"), user("a-1", "AGENT"), user("d-1", "DEFAULT"));

        ResolvedUserResult result = regexResolver.resolveUser(LOGIN_IDENTIFIER, ALLOWED_ATTRIBUTES, TENANT_DOMAIN);

        assertEquals(result.getResolvedStatus(), ResolvedUserResult.UserResolvedStatus.SUCCESS);
        assertEquals(result.getUser().getUserID(), "d-1");
    }

    @Test
    public void testFailsWhenNoUserMatches() throws Exception {

        excludeUserStores("PRIMARY");
        returnUsers(LOGIN_IDENTIFIER);

        ResolvedUserResult result = regexResolver.resolveUser(LOGIN_IDENTIFIER, ALLOWED_ATTRIBUTES, TENANT_DOMAIN);

        assertEquals(result.getResolvedStatus(), ResolvedUserResult.UserResolvedStatus.FAIL);
    }

    private void excludeUserStores(String... userStores) {

        mockedIdentityUtil.when(() -> IdentityUtil.getPropertyAsList(
                RegexResolver.EXCLUDED_USER_STORES_CONFIG))
                .thenReturn(Arrays.asList(userStores));
    }

    private void returnUsers(String identifier, User... users) throws Exception {

        when(userStoreManager.getUserListWithID(anyString(), anyString(), any())).thenReturn(Collections.emptyList());
        when(userStoreManager.getUserListWithID(EMAIL_CLAIM_URI, identifier, null))
                .thenAnswer(invocation -> new ArrayList<>(Arrays.asList(users)));
    }

    private static User user(String userId, String userStoreDomain) {

        User user = new User();
        user.setUserID(userId);
        user.setUsername(userId);
        user.setUserStoreDomain(userStoreDomain);
        return user;
    }
}
