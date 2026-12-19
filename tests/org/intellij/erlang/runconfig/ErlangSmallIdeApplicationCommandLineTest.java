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
import com.intellij.execution.configurations.RuntimeConfigurationError;
import com.intellij.execution.configurations.RuntimeConfigurationException;
import com.intellij.openapi.roots.ModuleRootManager;
import com.intellij.openapi.util.io.FileUtil;
import org.intellij.erlang.application.ErlangApplicationConfiguration;
import org.intellij.erlang.application.ErlangApplicationRunConfigurationType;
import org.intellij.erlang.application.ErlangApplicationRunningState;
import org.intellij.erlang.debugger.remote.ErlangRemoteDebugRunConfiguration;
import org.intellij.erlang.eunit.ErlangUnitRunConfiguration;
import org.intellij.erlang.eunit.ErlangUnitRunConfigurationType;
import org.intellij.erlang.jps.model.JpsErlangSdkType;
import org.intellij.erlang.sdk.ErlangSdkForSmallIdes;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.sdk.ErlangSystemUtil;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.io.File;
import java.io.IOException;

public class ErlangSmallIdeApplicationCommandLineTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final String SDK_HOME = new File("testData/mockSdk-R15B02").getAbsolutePath();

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

  public void testCheckConfigurationAcceptsValidApplication() throws RuntimeConfigurationException {
    assertNull(ModuleRootManager.getInstance(getModule()).getSdk());
    myFixture.addFileToProject("m.erl", "-module(m).\n-export([f/0]).\nf() -> ok.\n");
    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
    configuration.setModule(getModule());
    configuration.setModuleAndFunction("m f");

    configuration.checkConfiguration();
  }

  public void testCheckConfigurationReportsMissingEntryPoint() {
    assertNull(ModuleRootManager.getInstance(getModule()).getSdk());
    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
    configuration.setModule(getModule());
    configuration.setModuleAndFunction("");
    try {
      configuration.checkConfiguration();
      fail("RuntimeConfigurationError expected");
    }
    catch (RuntimeConfigurationError e) {
      assertEquals("Module and function aren't specified", e.getMessage());
    }
    catch (RuntimeConfigurationException e) {
      fail("Expected RuntimeConfigurationError, got " + e.getClass().getSimpleName() + ": " + e.getMessage());
    }
  }

  public void testCheckConfigurationReportsMissingFunction() {
    myFixture.addFileToProject("m.erl", "-module(m).\n-export([f/0]).\nf() -> ok.\n");
    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
    configuration.setModule(getModule());
    configuration.setModuleAndFunction("m nosuch");
    assertConfigurationError(configuration, "Module 'm' doesn't contain function 'nosuch' with 0 arguments");
  }

  public void testCheckConfigurationAcceptsSdkModuleEntryPoint() throws RuntimeConfigurationException {
    assertNull(ModuleRootManager.getInstance(getModule()).getSdk());
    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
    configuration.setModule(getModule());
    configuration.setModuleAndFunction("lists seq");
    configuration.setParams("1 3");

    configuration.checkConfiguration();

    configuration.setModuleAndFunction("nosuch_mod f");
    configuration.setParams("");
    assertConfigurationError(configuration, "Invalid module name 'nosuch_mod'");
  }

  public void testCheckConfigurationAcceptsCompiledBeamInCodePath() throws RuntimeConfigurationException, IOException {
    File ebinDir = FileUtil.createTempDirectory("erlang-compiled-only-ebin", null, true);
    File beamFile = new File(ebinDir, "compiled_only.beam");
    assertTrue(beamFile.createNewFile());

    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
    configuration.setModule(getModule());
    configuration.setModuleAndFunction("compiled_only f");
    configuration.setErlFlags("-pa \"" + ebinDir.getPath() + "\"");
    configuration.checkConfiguration();

    configuration.setErlFlags("-extra -pa \"" + ebinDir.getPath() + "\"");
    assertConfigurationError(configuration, "Invalid module name 'compiled_only'");
  }

  public void testCheckConfigurationAcceptsModuleInfo() throws RuntimeConfigurationException {
    myFixture.addFileToProject("m.erl", "-module(m).\n-export([f/0]).\nf() -> ok.\n");
    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
    configuration.setModule(getModule());
    configuration.setModuleAndFunction("m module_info");
    configuration.checkConfiguration();

    configuration.setParams("exports");
    configuration.checkConfiguration();

    configuration.setParams("a b");
    assertConfigurationError(configuration, "Module 'm' doesn't contain function 'module_info' with 2 arguments");
  }

  public void testCheckConfigurationReportsMissingExternalToolsSdk() {
    ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), "");
    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
    configuration.setModule(getModule());
    configuration.setModuleAndFunction("m f");
    assertConfigurationError(configuration, "Erlang SDK path is not set in Settings | Erlang External Tools");
  }

  public void testCheckConfigurationReportsMissingAndUnknownModule() {
    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
    configuration.setModule(null);
    assertConfigurationError(configuration, "Module not specified");

    configuration.setModuleName("no_such_module");
    assertConfigurationError(configuration, "Module 'no_such_module' doesn't exist in the project");
  }

  public void testCheckConfigurationAcceptsEunitAndRemoteDebugAndChecksWorkDirectory() throws RuntimeConfigurationException, IOException {
    File missingDir = new File(FileUtil.createTempDirectory("erlang-small-ide-workdir", null, true), "missing");

    ErlangUnitRunConfiguration eunit =
      new ErlangUnitRunConfiguration(getProject(), "eunit", ErlangUnitRunConfigurationType.getInstance());
    eunit.setModule(getModule());
    eunit.checkConfiguration();
    eunit.setWorkDirectory(missingDir.getPath());
    assertConfigurationError(eunit, "Incorrect path to working directory.");

    ErlangRemoteDebugRunConfiguration remoteDebug = new ErlangRemoteDebugRunConfiguration(getProject(), "remote");
    remoteDebug.setModule(getModule());
    remoteDebug.checkConfiguration();
    remoteDebug.setWorkDirectory(missingDir.getPath());
    assertConfigurationError(remoteDebug, "Incorrect path to working directory.");
  }

  private static void assertConfigurationError(ErlangRunConfigurationBase<?> configuration, String expectedMessage) {
    try {
      configuration.checkConfiguration();
      fail("RuntimeConfigurationError expected: " + expectedMessage);
    }
    catch (RuntimeConfigurationError e) {
      assertEquals(expectedMessage, e.getMessage());
    }
    catch (RuntimeConfigurationException e) {
      fail("Expected RuntimeConfigurationError, got " + e.getClass().getSimpleName() + ": " + e.getMessage());
    }
  }
}
