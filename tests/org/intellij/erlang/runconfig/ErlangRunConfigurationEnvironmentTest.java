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
import com.intellij.execution.executors.DefaultRunExecutor;
import com.intellij.execution.configuration.EnvironmentVariablesData;
import com.intellij.execution.configurations.GeneralCommandLine;
import com.intellij.execution.configurations.RuntimeConfigurationError;
import com.intellij.execution.configurations.RuntimeConfigurationException;
import com.intellij.execution.configurations.RuntimeConfigurationWarning;
import com.intellij.execution.runners.ExecutionEnvironment;
import com.intellij.execution.runners.ExecutionEnvironmentBuilder;
import com.intellij.openapi.module.ModuleManager;
import com.intellij.openapi.options.ConfigurationException;
import com.intellij.openapi.options.SettingsEditor;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.roots.ModuleRootManager;
import com.intellij.openapi.roots.ModuleRootModificationUtil;
import com.intellij.openapi.util.Disposer;
import com.intellij.openapi.util.JDOMUtil;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import org.intellij.erlang.application.ErlangApplicationConfiguration;
import org.intellij.erlang.application.ErlangApplicationRunConfigurationType;
import org.intellij.erlang.application.ErlangApplicationRunningState;
import org.intellij.erlang.application.ui.ErlangRunConfigurationEditorForm;
import org.intellij.erlang.eunit.ErlangUnitRunConfiguration;
import org.intellij.erlang.eunit.ErlangUnitRunConfigurationType;
import org.intellij.erlang.eunit.ErlangUnitRunningState;
import org.intellij.erlang.eunit.ui.ErlangUnitRunConfigurationEditorForm;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.sdk.ErlangSystemUtil;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jdom.Element;
import org.jetbrains.annotations.NotNull;

import java.io.File;
import java.io.IOException;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

public class ErlangRunConfigurationEnvironmentTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final EnvironmentVariablesData ENV_DATA =
    EnvironmentVariablesData.create(Map.of("ERL_LIBS", "/opt/erlang/libs"), false);

  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return new DefaultLightProjectDescriptor() {
      @Override
      public Sdk getSdk() {
        return ErlangSdkType.createMockSdk("testData/mockSdk-R15B02/", ErlangSdkRelease.V_R15B02);
      }
    };
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    setUpProjectSdk();
  }

  public void testApplicationEnvironmentIsSerialized() {
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setErlFlags("+P 1000");
    configuration.setEnvData(ENV_DATA);

    ErlangApplicationConfiguration restored = createApplicationConfiguration();
    restored.readExternal(writeExternal(configuration));

    assertEquals(ENV_DATA, restored.getEnvData());
    assertEquals("+P 1000", restored.getErlFlags());
  }

  public void testStopErlangIsSerialized() {
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setStopErlang(false);

    ErlangApplicationConfiguration restored = createApplicationConfiguration();
    restored.readExternal(writeExternal(configuration));

    assertFalse(restored.isStopErlang());
  }

  public void testStopErlangIsKeptByCopy() throws ExecutionException {
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setModuleAndFunction("sample start");
    configuration.setStopErlang(false);

    ErlangApplicationConfiguration copy = (ErlangApplicationConfiguration)configuration.clone();

    assertFalse(copy.isStopErlang());
    GeneralCommandLine commandLine = getCommand(new ErlangApplicationRunningState(null, getModule(), copy));
    assertFalse(commandLine.getCommandLineString(), commandLine.getParametersList().getList().contains("stop"));
  }

  public void testStopErlangDefaultsToTrueWhenNotStored() {
    Element element = writeExternal(createApplicationConfiguration());
    assertTrue(element.getChildren("option").removeIf(option -> "stopErlang".equals(option.getAttributeValue("name"))));
    assertFalse(JDOMUtil.write(element).contains("stopErlang"));

    ErlangApplicationConfiguration restored = createApplicationConfiguration();
    restored.readExternal(element);

    assertTrue(restored.isStopErlang());
  }

  public void testUnitEnvironmentIsSerialized() {
    ErlangUnitRunConfiguration configuration = createUnitConfiguration();
    configuration.getConfigData().setModuleNames(Set.of("sample_tests"));
    configuration.setEnvData(ENV_DATA);

    ErlangUnitRunConfiguration restored = createUnitConfiguration();
    restored.readExternal(writeExternal(configuration));

    assertEquals(ENV_DATA, restored.getEnvData());
    assertEquals(Set.of("sample_tests"), restored.getConfigData().getModuleNames());
  }

  public void testDefaultEnvironmentIsNotWritten() {
    Element element = writeExternal(createApplicationConfiguration());
    assertNull(element.getChild("envs"));
    assertFalse(JDOMUtil.write(element).contains("envData"));

    ErlangApplicationConfiguration restored = createApplicationConfiguration();
    restored.readExternal(element);
    assertEquals(EnvironmentVariablesData.DEFAULT, restored.getEnvData());
  }

  public void testApplicationEditorKeepsEnvironment() throws ConfigurationException {
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setEnvData(ENV_DATA);
    ErlangApplicationConfiguration edited = createApplicationConfiguration();

    applyThroughEditor(new ErlangRunConfigurationEditorForm(getProject()), configuration, edited);
    assertEquals(ENV_DATA, edited.getEnvData());
  }

  public void testUnitEditorKeepsEnvironment() throws ConfigurationException {
    ErlangUnitRunConfiguration configuration = createUnitConfiguration();
    configuration.setEnvData(ENV_DATA);
    ErlangUnitRunConfiguration edited = createUnitConfiguration();

    applyThroughEditor(new ErlangUnitRunConfigurationEditorForm(getProject()), configuration, edited);
    assertEquals(ENV_DATA, edited.getEnvData());
  }

  public void testApplicationCommandLineEnvironment() throws ExecutionException {
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setModuleAndFunction("sample start");
    configuration.setEnvData(ENV_DATA);

    assertEnvironment(getCommand(new ErlangApplicationRunningState(null, getModule(), configuration)));
  }

  public void testUnitCommandLineEnvironment() throws ExecutionException {
    ErlangUnitRunConfiguration configuration = createUnitConfiguration();
    configuration.getConfigData().setModuleNames(Set.of("sample_tests"));
    configuration.setEnvData(ENV_DATA);

    assertEnvironment(getCommand(new ErlangUnitRunningState(null, getModule(), configuration)));
  }

  public void testDefaultCommandLineEnvironment() {
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setModuleAndFunction("sample start");

    GeneralCommandLine commandLine = commandLineWithParentEnvironment(Map.of());
    new ErlangApplicationRunningState(null, getModule(), configuration).setEnvironment(commandLine);
    assertEquals(Map.of("ERL_CRASH_DUMP_BYTES", "0"), commandLine.getEnvironment());
    assertEquals(GeneralCommandLine.ParentEnvironmentType.CONSOLE, commandLine.getParentEnvironmentType());
  }

  public void testInheritedCrashDumpPathIsPreserved() {
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setModuleAndFunction("sample start");

    GeneralCommandLine commandLine = commandLineWithParentEnvironment(Map.of("ERL_CRASH_DUMP", "/tmp/inherited.dump"));
    new ErlangApplicationRunningState(null, getModule(), configuration).setEnvironment(commandLine);
    assertEmpty(commandLine.getEnvironment().keySet());
    assertEquals("/tmp/inherited.dump", commandLine.getEffectiveEnvironment().get("ERL_CRASH_DUMP"));
    assertNull(commandLine.getEffectiveEnvironment().get("ERL_CRASH_DUMP_BYTES"));
  }

  public void testInheritedCrashDumpBytesIsPreserved() {
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setModuleAndFunction("sample start");

    GeneralCommandLine commandLine = commandLineWithParentEnvironment(Map.of("ERL_CRASH_DUMP_BYTES", "1024"));
    new ErlangApplicationRunningState(null, getModule(), configuration).setEnvironment(commandLine);
    assertEmpty(commandLine.getEnvironment().keySet());
    assertEquals("1024", commandLine.getEffectiveEnvironment().get("ERL_CRASH_DUMP_BYTES"));
  }

  public void testInheritedCrashDumpIsIgnoredWhenParentEnvironmentDisabled() {
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setModuleAndFunction("sample start");
    configuration.setEnvData(EnvironmentVariablesData.create(Map.of(), false));

    GeneralCommandLine commandLine = commandLineWithParentEnvironment(Map.of("ERL_CRASH_DUMP_BYTES", "1024"));
    new ErlangApplicationRunningState(null, getModule(), configuration).setEnvironment(commandLine);
    assertEquals(Map.of("ERL_CRASH_DUMP_BYTES", "0"), commandLine.getEnvironment());
    assertEquals("0", commandLine.getEffectiveEnvironment().get("ERL_CRASH_DUMP_BYTES"));
  }

  public void testUserCrashDumpPathIsPreserved() throws ExecutionException {
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setModuleAndFunction("sample start");
    configuration.setEnvData(EnvironmentVariablesData.create(Map.of("ERL_CRASH_DUMP", "/tmp/custom.dump"), false));

    GeneralCommandLine commandLine = getCommand(new ErlangApplicationRunningState(null, getModule(), configuration));
    assertEquals(Map.of("ERL_CRASH_DUMP", "/tmp/custom.dump"), commandLine.getEnvironment());
  }

  public void testUserCrashDumpBytesIsPreserved() throws ExecutionException {
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setModuleAndFunction("sample start");
    configuration.setEnvData(EnvironmentVariablesData.create(Map.of("ERL_CRASH_DUMP_BYTES", "1024"), false));

    GeneralCommandLine commandLine = getCommand(new ErlangApplicationRunningState(null, getModule(), configuration));
    assertEquals(Map.of("ERL_CRASH_DUMP_BYTES", "1024"), commandLine.getEnvironment());
  }

  public void testValidModulesAreTheModulesOfTheProject() {
    List<?> modules = List.of(ModuleManager.getInstance(getProject()).getModules());
    assertContainsElements(modules, getModule());
    assertSameElements(createApplicationConfiguration().getValidModules(), modules.toArray());
  }

  public void testMissingWorkDirectoryIsAnError() throws IOException {
    File dir = new File(FileUtil.createTempDirectory("erlang-workdir", null, true), "missing");
    assertWorkDirectoryError(dir.getPath(), "Incorrect path to working directory.");
  }

  public void testFileAsWorkDirectoryIsAnError() throws IOException {
    File file = new File(FileUtil.createTempDirectory("erlang-workdir", null, true), "file.txt");
    assertTrue(file.createNewFile());
    assertWorkDirectoryError(file.getPath(), "Incorrect path to working directory.");
  }

  public void testExistingWorkDirectoryIsAccepted() throws Exception {
    myFixture.addFileToProject("sample.erl", "-module(sample).\n-export([start/0]).\nstart() -> ok.\n");
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setModule(getModule());
    configuration.setModuleAndFunction("sample start");
    configuration.setWorkDirectory(FileUtil.createTempDirectory("erlang-workdir", null, true).getPath());
    configuration.checkConfiguration();
    configuration.setWorkDirectory("");
    configuration.checkConfiguration();
  }

  public void testMissingModuleSdkProducesWarningInIdea() {
    assertFalse(ErlangSystemUtil.isSmallIde());
    Sdk originalSdk = ModuleRootManager.getInstance(getModule()).getSdk();
    assertNotNull(originalSdk);
    ModuleRootModificationUtil.setModuleSdk(getModule(), null);
    try {
      ErlangApplicationConfiguration configuration = createApplicationConfiguration();
      configuration.setModule(getModule());
      configuration.checkConfiguration();
      fail("RuntimeConfigurationWarning expected");
    }
    catch (RuntimeConfigurationWarning e) {
      assertEquals("No JDK specified for module '" + getModule().getName() + "'", e.getMessage());
    }
    catch (RuntimeConfigurationException e) {
      fail("Expected RuntimeConfigurationWarning, got " + e.getClass().getSimpleName() + ": " + e.getMessage());
    }
    finally {
      ModuleRootModificationUtil.setModuleSdk(getModule(), originalSdk);
    }
  }

  public void testCheckSettingsBeforeRunFindsModulesWithNifs() {
    myFixture.addFileToProject("with_nif.erl", "-module(with_nif).\ninit() -> erlang:load_nif(\"./with_nif\", 0).\n");
    myFixture.addFileToProject("without_nif.erl", "-module(without_nif).\ninit() -> ok.\n");
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setModule(getModule());
    assertEmpty(configuration.getDebugOptions().getModulesNotToInterpret());

    configuration.checkSettingsBeforeRun();

    assertEquals(Set.of("with_nif"), configuration.getDebugOptions().getModulesNotToInterpret());
  }

  public void testCheckSettingsBeforeRunKeepsModulesWhenAutoUpdateIsOff() {
    myFixture.addFileToProject("with_nif.erl", "-module(with_nif).\ninit() -> erlang:load_nif(\"./with_nif\", 0).\n");
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setModule(getModule());
    ErlangRunConfigurationBase.ErlangDebugOptions debugOptions = new ErlangRunConfigurationBase.ErlangDebugOptions();
    debugOptions.setAutoUpdateModulesNotToInterpret(false);
    debugOptions.setModulesNotToInterpret(Set.of("manual"));
    configuration.setDebugOptions(debugOptions);

    configuration.checkSettingsBeforeRun();

    assertEquals(Set.of("manual"), configuration.getDebugOptions().getModulesNotToInterpret());
  }

  public void testStateNeedsModule() throws ExecutionException {
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    ExecutionEnvironment environment = ExecutionEnvironmentBuilder
      .create(getProject(), DefaultRunExecutor.getRunExecutorInstance(), configuration).runner(new ErlangRunner()).build();
    assertNull(configuration.getState(DefaultRunExecutor.getRunExecutorInstance(), environment));

    configuration.setModule(getModule());
    ErlangRunningState state = configuration.getState(DefaultRunExecutor.getRunExecutorInstance(), environment);
    assertInstanceOf(state, ErlangApplicationRunningState.class);
  }

  public void testDebugOptionsEquality() {
    ErlangRunConfigurationBase.ErlangDebugOptions options = debugOptions(true, "a");
    assertTrue(options.equals(options));
    assertFalse(options.equals(null));
    assertFalse(options.equals("a"));
    assertEquals(debugOptions(true, "a"), options);
    assertEquals(debugOptions(true, "a").hashCode(), options.hashCode());
    assertFalse(options.equals(debugOptions(false, "a")));
    assertFalse(options.equals(debugOptions(true, "b")));
    assertFalse(debugOptions(false).hashCode() == debugOptions(true).hashCode());
  }

  public void testDebugOptionsAreSerialized() {
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setDebugOptions(debugOptions(false, "nif_a", "nif_b"));

    ErlangApplicationConfiguration restored = createApplicationConfiguration();
    restored.readExternal(writeExternal(configuration));

    assertEquals(debugOptions(false, "nif_a", "nif_b"), restored.getDebugOptions());
  }

  private static ErlangRunConfigurationBase.ErlangDebugOptions debugOptions(boolean autoUpdate, String... modules) {
    ErlangRunConfigurationBase.ErlangDebugOptions options = new ErlangRunConfigurationBase.ErlangDebugOptions();
    options.setAutoUpdateModulesNotToInterpret(autoUpdate);
    options.setModulesNotToInterpret(new HashSet<>(Set.of(modules)));
    return options;
  }

  private void assertWorkDirectoryError(String workDirectory, String expectedMessage) {
    ErlangApplicationConfiguration configuration = createApplicationConfiguration();
    configuration.setModule(getModule());
    configuration.setWorkDirectory(workDirectory);
    try {
      configuration.checkConfiguration();
      fail("no error for working directory " + workDirectory);
    }
    catch (RuntimeConfigurationError e) {
      assertEquals(expectedMessage, e.getLocalizedMessage());
    }
    catch (RuntimeConfigurationException e) {
      fail("unexpected " + e.getLocalizedMessage());
    }
  }

  private static void assertEnvironment(GeneralCommandLine commandLine) {
    assertEquals(Map.of("ERL_LIBS", "/opt/erlang/libs", "ERL_CRASH_DUMP_BYTES", "0"), commandLine.getEnvironment());
    assertEquals(GeneralCommandLine.ParentEnvironmentType.NONE, commandLine.getParentEnvironmentType());
  }

  private static <T extends ErlangRunConfigurationBase<?>> void applyThroughEditor(SettingsEditor<T> editor, T from, T to)
    throws ConfigurationException {
    try {
      editor.resetFrom(from);
      editor.applyTo(to);
    }
    finally {
      Disposer.dispose(editor);
    }
  }

  private static GeneralCommandLine commandLineWithParentEnvironment(Map<String, String> parentEnvironment) {
    return new GeneralCommandLine() {
      @Override
      public @NotNull Map<String, String> getParentEnvironment() {
        return parentEnvironment;
      }
    };
  }

  private static GeneralCommandLine getCommand(ErlangRunningState state) throws ExecutionException {
    return state.getCommand();
  }

  private static Element writeExternal(ErlangRunConfigurationBase<?> configuration) {
    Element element = new Element("configuration");
    configuration.writeExternal(element);
    return element;
  }

  private ErlangApplicationConfiguration createApplicationConfiguration() {
    return new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
  }

  private ErlangUnitRunConfiguration createUnitConfiguration() {
    return new ErlangUnitRunConfiguration(getProject(), "eunit", ErlangUnitRunConfigurationType.getInstance());
  }
}
