/*
 * Copyright (c) 2018, WSO2 Inc. (http://www.wso2.org) All Rights Reserved.
 *
 * WSO2 Inc. licenses this file to you under the Apache License,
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

package org.wso2.carbon.identity.user.endpoint.impl;

import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.BeforeMethod;
import org.testng.annotations.Test;
import org.wso2.carbon.context.PrivilegedCarbonContext;
import org.wso2.carbon.identity.user.endpoint.util.Utils;
import org.wso2.carbon.user.core.service.RealmService;
import org.wso2.carbon.user.core.tenant.TenantManager;
import org.wso2.carbon.utils.multitenancy.MultitenantConstants;

import java.nio.charset.StandardCharsets;
import java.util.Base64;

import static org.mockito.ArgumentMatchers.anyString;

public class PiInfoApiServiceImplTest {

    private static final String TENANT_DOMAIN = "abc.com";
    private static final String ANOTHER_TENANT_DOMAIN = "xyz.com";

    private MockedStatic<Utils> mockedUtils;
    private MockedStatic<PrivilegedCarbonContext> mockedPrivilegedCarbonContext;
    private PrivilegedCarbonContext privilegedCarbonContext;

    @BeforeMethod
    public void setUp() {

        System.setProperty("carbon.home", "src/test/resources");
        mockedUtils = Mockito.mockStatic(Utils.class);
        privilegedCarbonContext = Mockito.mock(PrivilegedCarbonContext.class);
        mockedPrivilegedCarbonContext = Mockito.mockStatic(PrivilegedCarbonContext.class);
        mockedPrivilegedCarbonContext.when(PrivilegedCarbonContext::getThreadLocalCarbonContext)
                .thenReturn(privilegedCarbonContext);
    }

    @AfterMethod
    public void tearDown() {

        mockedPrivilegedCarbonContext.close();
        mockedUtils.close();
    }

    @Test
    public void testGetUserById() throws Exception {

        mockUserInformationRetrieval();
        mockTenantDomainInContext(MultitenantConstants.SUPER_TENANT_DOMAIN_NAME);

        PiInfoApiServiceImpl piInfoApiService = new PiInfoApiServiceImpl();
        Assert.assertEquals(piInfoApiService.getUserById(encode("dummyUser")).getStatus(), 200);
    }

    @Test
    public void testGetUserByIdOfSameTenant() throws Exception {

        mockUserInformationRetrieval();
        mockTenantDomainInContext(TENANT_DOMAIN);

        PiInfoApiServiceImpl piInfoApiService = new PiInfoApiServiceImpl();
        Assert.assertEquals(piInfoApiService.getUserById(encode("dummyUser@" + TENANT_DOMAIN)).getStatus(), 200);
    }

    @Test
    public void testGetUserByIdOfAnotherTenantIsRejected() throws Exception {

        mockUserInformationRetrieval();
        mockTenantDomainInContext(TENANT_DOMAIN);

        PiInfoApiServiceImpl piInfoApiService = new PiInfoApiServiceImpl();
        Assert.assertEquals(piInfoApiService.getUserById(encode("dummyUser@" + ANOTHER_TENANT_DOMAIN)).getStatus(), 400,
                "A tenant should not be able to retrieve information of a user belonging to another tenant.");
    }

    @Test
    public void testGetUserByIdOfSuperTenantFromAnotherTenantIsRejected() throws Exception {

        mockUserInformationRetrieval();
        mockTenantDomainInContext(TENANT_DOMAIN);

        PiInfoApiServiceImpl piInfoApiService = new PiInfoApiServiceImpl();
        Assert.assertEquals(piInfoApiService.getUserById(encode("dummyUser")).getStatus(), 400,
                "A tenant should not be able to retrieve information of a super tenant user.");
    }

    @Test
    public void testSuperTenantCannotGetUserByIdOfAnotherTenant() throws Exception {

        mockUserInformationRetrieval();
        mockTenantDomainInContext(MultitenantConstants.SUPER_TENANT_DOMAIN_NAME);

        PiInfoApiServiceImpl piInfoApiService = new PiInfoApiServiceImpl();
        Assert.assertEquals(piInfoApiService.getUserById(encode("dummyUser@" + ANOTHER_TENANT_DOMAIN)).getStatus(), 400,
                "The super tenant should not be able to retrieve information of a user in another tenant.");
    }

    @Test
    public void testGetUserByIdWithoutTenantDomainInContextIsRejected() throws Exception {

        mockUserInformationRetrieval();
        mockTenantDomainInContext(null);

        PiInfoApiServiceImpl piInfoApiService = new PiInfoApiServiceImpl();
        Assert.assertEquals(piInfoApiService.getUserById(encode("dummyUser@" + ANOTHER_TENANT_DOMAIN)).getStatus(), 400,
                "The request should be rejected when the tenant domain cannot be resolved from the context.");
    }

    private void mockUserInformationRetrieval() throws Exception {

        RealmService realmService = Mockito.mock(RealmService.class);
        TenantManager tenantManager = Mockito.mock(TenantManager.class);
        Mockito.when(tenantManager.getTenantId(anyString())).thenReturn(-1234);
        Mockito.when(realmService.getTenantManager()).thenReturn(tenantManager);

        mockedUtils.when(Utils::getRealmService).thenReturn(realmService);
        mockedUtils.when(Utils::getUserInformationService).thenReturn(new MockUserInformationService());
    }

    private void mockTenantDomainInContext(String tenantDomain) {

        Mockito.when(privilegedCarbonContext.getTenantDomain()).thenReturn(tenantDomain);
    }

    private String encode(String username) {

        return Base64.getUrlEncoder().encodeToString(username.getBytes(StandardCharsets.UTF_8));
    }
}
