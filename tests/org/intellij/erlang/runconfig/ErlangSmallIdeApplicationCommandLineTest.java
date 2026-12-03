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

package org.intellij.erlang.runconfig;

import com.intellij.execution.ExecutionException;
import com.intellij.execution.configurations.GeneralCommandLine;
import com.intellij.openapi.roots.ModuleRootManager;
import org.intellij.erlang.application.ErlangApplicationConfiguration;
import org.intellij.erlang.application.ErlangApplicationRunConfigurationType;
import org.intellij.erlang.application.ErlangApplicationRunningState;
import org.intellij.erlang.jps.model.JpsErlangSdkType;
import org.intellij.erlang.sdk.ErlangSdkForSmallIdes;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.sdk.ErlangSystemUtil;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

public class ErlangSmallIdeApplicationCommandLineTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final String SDK_HOME = "testData/mockSdk-R15B02/";

  public ErlangSmallIdeApplicationCommandLineTest() {
    super(true);
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    ErlangSdkType.createMockSdk(SDK_HOME, ErlangSdkRelease.V_R15B02);
    ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), SDK_HOME);
  }

  @Override
  protected void tearDown() throws Exception {
    try {
      ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), "");
    }
    finally {
      super.tearDown();
    }
  }

  // #1932: outside IntelliJ IDEA the module has no SDK; the run must start erl of the Erlang SDK of Erlang External Tools
  public void testErlOfExternalToolsSdkIsUsed() throws Exception {
    assertTrue(ErlangSystemUtil.isSmallIde());
    assertNull(ModuleRootManager.getInstance(getModule()).getSdk());
    String sdkHome = ErlangSdkType.getSdkPath(getProject());
    assertNotNull(sdkHome);

    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
    configuration.setModuleAndFunction("m f");
    GeneralCommandLine commandLine = new GeneralCommandLine();
    new ErlangApplicationRunningState(null, getModule(), configuration).setExePath(commandLine);

    assertEquals(JpsErlangSdkType.getByteCodeInterpreterExecutable(sdkHome).getAbsolutePath(), commandLine.getExePath());
  }

  public void testNoExternalToolsSdk() {
    ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), "");
    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
    configuration.setModuleAndFunction("m f");
    try {
      new ErlangApplicationRunningState(null, getModule(), configuration).setExePath(new GeneralCommandLine());
      fail("a missing Erlang SDK must stop the run");
    }
    catch (ExecutionException e) {
      assertEquals("Erlang SDK path is not set in Settings | Erlang External Tools.", e.getMessage());
    }
  }
}
