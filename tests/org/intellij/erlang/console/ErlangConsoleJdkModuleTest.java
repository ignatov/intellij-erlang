/*
 * Copyright 2012-2026 Sergey Ignatov
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 * http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.intellij.erlang.console;

import com.intellij.execution.ExecutionException;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.roots.ModuleRootManager;
import com.intellij.testFramework.IdeaTestUtil;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

public class ErlangConsoleJdkModuleTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return new DefaultLightProjectDescriptor(IdeaTestUtil::getMockJdk17);
  }

  // #1965: the home of an SDK that is not an Erlang SDK is not taken as the Erlang home
  public void testJdkOfModuleIsNotUsed() {
    Sdk sdk = ModuleRootManager.getInstance(getModule()).getSdk();
    assertNotNull(sdk);
    assertNotSame(ErlangSdkType.getInstance(), sdk.getSdkType());

    ErlangConsoleRunConfiguration configuration = new ErlangConsoleRunConfiguration("console", getProject());
    configuration.getConfigurationModule().setModule(getModule());
    try {
      ErlangConsoleCommandLineState.createCommandLine(configuration);
      fail("ExecutionException expected");
    }
    catch (ExecutionException e) {
      assertEquals("Erlang SDK is not configured", e.getMessage());
    }
  }
}
