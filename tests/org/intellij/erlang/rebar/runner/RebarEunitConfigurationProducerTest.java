/*
 * Copyright 2012-2014 Sergey Ignatov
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

package org.intellij.erlang.rebar.runner;

import com.intellij.execution.Location;
import com.intellij.execution.PsiLocation;
import com.intellij.execution.actions.ConfigurationContext;
import com.intellij.execution.actions.ConfigurationFromContext;
import com.intellij.execution.actions.RunConfigurationProducer;
import com.intellij.openapi.actionSystem.CommonDataKeys;
import com.intellij.openapi.actionSystem.PlatformCoreDataKeys;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.util.Disposer;
import com.intellij.openapi.util.Ref;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.vfs.LocalFileSystem;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiManager;
import com.intellij.testFramework.MapDataContext;
import com.intellij.testFramework.PsiTestUtil;
import com.intellij.testFramework.fixtures.BasePlatformTestCase;

import java.io.File;
import java.io.IOException;
import org.intellij.erlang.eunit.ErlangUnitRunConfigurationProducer;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.rebar.settings.RebarSettings;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

public class RebarEunitConfigurationProducerTest extends BasePlatformTestCase {
  private static final String A = "-module(a).\n-include_lib(\"eunit/include/eunit.hrl\").\na1_test() -> ok.\nhelper(X) -> X.\n";
  private static final String B = "-module(b).\n-include_lib(\"eunit/include/eunit.hrl\").\nb1_test() -> ok.\n";
  private static final String PLAIN = "-module(plain).\nplain_test() -> ok.\n";

  public void testConfigurationForTestFunction() {
    useRebar("rebar3");
    ErlangFile a = addRebarProjectFile("a.erl", A);
    ConfigurationFromContext fromContext = createConfiguration(function(a, "a1_test"), a);
    assertNotNull(fromContext);
    RebarEunitRunConfiguration configuration = (RebarEunitRunConfiguration) fromContext.getConfiguration();
    assertEquals("a:a1_test", configuration.getName());
    assertEquals("eunit --test=a:a1_test", configuration.getCommand());
    assertTrue(configuration.isSkipDependencies());
    assertEquals(getModule(), configuration.getConfigurationModule().getModule());
  }

  public void testSetupTurnsOnSkipDependencies() {
    useRebar("rebar3");
    ErlangFile a = addRebarProjectFile("a.erl", A);
    ErlangFunction function = function(a, "a1_test");
    RebarEunitRunConfiguration configuration = configuration("x", false);
    assertTrue(getProducer().setupConfigurationFromContext(configuration, createContext(function, a), new Ref<>(function)));
    assertEquals("eunit --test=a:a1_test", configuration.getCommand());
    assertTrue(configuration.isSkipDependencies());
  }

  public void testRebar2ConfigurationForTestFunction() {
    useRebar("rebar");
    ErlangFile a = addRebarProjectFile("a.erl", A);
    RebarEunitRunConfiguration configuration = createRebarConfiguration(function(a, "a1_test"), a);
    assertEquals("a:a1_test", configuration.getName());
    assertEquals("eunit suites=a tests=a1_test", configuration.getCommand());
  }

  public void testConfigurationForSuiteIsNamedAfterModule() {
    useRebar("rebar3");
    ErlangFile a = addRebarProjectFile("a.erl", A);
    // a function with arguments is not a test, so the whole suite is run
    RebarEunitRunConfiguration configuration = createRebarConfiguration(function(a, "helper"), a);
    assertEquals("a", configuration.getName());
    assertEquals("eunit --module=a", configuration.getCommand());
  }

  public void testConfigurationForSeveralSuites() {
    useRebar("rebar3");
    ErlangFile a = addRebarProjectFile("a.erl", A);
    ErlangFile b = (ErlangFile) myFixture.addFileToProject("b.erl", B);
    RebarEunitRunConfiguration configuration = createRebarConfiguration(a.getFirstChild(), a, b);
    assertEquals("a and 1 more", configuration.getName());
    assertEquals("eunit --module=a,b", configuration.getCommand());
  }

  public void testConfigurationForTestFunctionWithSeveralSuitesIsNamedAfterFunction() {
    useRebar("rebar3");
    ErlangFile a = addRebarProjectFile("a.erl", A);
    ErlangFile b = (ErlangFile) myFixture.addFileToProject("b.erl", B);
    RebarEunitRunConfiguration configuration = createRebarConfiguration(function(a, "a1_test"), a, b);
    assertEquals("a:a1_test", configuration.getName());
  }

  public void testNoConfigurationWithoutEunit() {
    useRebar("rebar3");
    ErlangFile plain = addRebarProjectFile("plain.erl", PLAIN);
    assertNull(createConfiguration(function(plain, "plain_test"), plain));
  }

  public void testNoConfigurationWithoutSelectedSuite() {
    useRebar("rebar3");
    ErlangFile a = addRebarProjectFile("a.erl", A);
    assertNull(createConfiguration(function(a, "a1_test")));
  }

  public void testNoConfigurationWithoutRebarPath() {
    useRebar("");
    ErlangFile a = addRebarProjectFile("a.erl", A);
    assertNull(createConfiguration(function(a, "a1_test"), a));
  }

  public void testNoConfigurationWithoutRebarConfig() {
    useRebar("rebar3");
    ErlangFile a = (ErlangFile) myFixture.addFileToProject("a.erl", A);
    assertNull(createConfiguration(function(a, "a1_test"), a));
  }

  public void testRebarConfigBelowTheContentRoot() {
    useRebar("rebar3");
    PsiFile rebarConfig = myFixture.addFileToProject("services/foo/rebar.config", "{erl_opts, [debug_info]}.\n");
    ErlangFile tests = (ErlangFile) myFixture.addFileToProject(
      "services/foo/test/foo_tests.erl",
      "-module(foo_tests).\n-include_lib(\"eunit/include/eunit.hrl\").\na_test() -> ok.\n");
    ConfigurationContext context = createContext(function(tests, "a_test"), tests);

    ConfigurationFromContext fromContext = getProducer().createConfigurationFromContext(context);
    if (fromContext != null) {
      RebarEunitRunConfiguration configuration = (RebarEunitRunConfiguration) fromContext.getConfiguration();
      assertEquals(rebarConfig.getVirtualFile().getParent().getPath(),
                   RebarRunningStateUtil.getWorkingDirectory(configuration));
    }
    else {
      assertNotNull(RunConfigurationProducer.getInstance(ErlangUnitRunConfigurationProducer.class).createConfigurationFromContext(context));
    }
  }

  public void testEunitProducerStepsAsideWhenRebarConfigIsBelowContentRoot() {
    useRebar("rebar3");
    PsiFile rebarConfig = myFixture.addFileToProject("services/foo/rebar.config", "{erl_opts, [debug_info]}.\n");
    ErlangFile tests = (ErlangFile) myFixture.addFileToProject(
      "services/foo/test/foo_tests.erl",
      "-module(foo_tests).\n-include_lib(\"eunit/include/eunit.hrl\").\na_test() -> ok.\n");
    ConfigurationContext context = createContext(function(tests, "a_test"), tests);

    ConfigurationFromContext fromContext = getProducer().createConfigurationFromContext(context);
    assertNotNull(fromContext);
    RebarEunitRunConfiguration configuration = (RebarEunitRunConfiguration) fromContext.getConfiguration();
    assertEquals(rebarConfig.getVirtualFile().getParent().getPath(),
                 RebarRunningStateUtil.getWorkingDirectory(configuration));
    assertNull(RunConfigurationProducer.getInstance(ErlangUnitRunConfigurationProducer.class).createConfigurationFromContext(context));
  }

  public void testUnrelatedRebarConfigOffersEunitNotRebar() {
    useRebar("rebar3");
    myFixture.addFileToProject("deps/other/rebar.config", "{erl_opts, [debug_info]}.\n");
    ErlangFile tests = (ErlangFile) myFixture.addFileToProject(
      "test/foo_tests.erl",
      "-module(foo_tests).\n-include_lib(\"eunit/include/eunit.hrl\").\na_test() -> ok.\n");
    ConfigurationContext context = createContext(function(tests, "a_test"), tests);

    assertNull(getProducer().createConfigurationFromContext(context));
    assertNotNull(RunConfigurationProducer.getInstance(ErlangUnitRunConfigurationProducer.class).createConfigurationFromContext(context));
  }

  public void testUmbrellaProjectUsesOutermostRebarConfig() {
    useRebar("rebar3");
    PsiFile rootConfig = myFixture.addFileToProject("rebar.config", "{erl_opts, [debug_info]}.\n");
    myFixture.addFileToProject("apps/app1/rebar.config", "{erl_opts, [debug_info]}.\n");
    ErlangFile tests = (ErlangFile) myFixture.addFileToProject(
      "apps/app1/test/app1_tests.erl",
      "-module(app1_tests).\n-include_lib(\"eunit/include/eunit.hrl\").\na_test() -> ok.\n");
    ConfigurationContext context = createContext(function(tests, "a_test"), tests);

    ConfigurationFromContext fromContext = getProducer().createConfigurationFromContext(context);
    assertNotNull(fromContext);
    RebarEunitRunConfiguration configuration = (RebarEunitRunConfiguration) fromContext.getConfiguration();
    assertEquals("", configuration.getWorkingDirectory());
    assertEquals(rootConfig.getVirtualFile().getParent().getPath(),
                 RebarRunningStateUtil.getWorkingDirectory(configuration));
  }

  public void testIsConfigurationFromContextDistinguishesWorkingDirectory() {
    useRebar("rebar3");
    myFixture.addFileToProject("services/foo/rebar.config", "{erl_opts, [debug_info]}.\n");
    myFixture.addFileToProject("services/bar/rebar.config", "{erl_opts, [debug_info]}.\n");
    String testText = "-module(foo_tests).\n-include_lib(\"eunit/include/eunit.hrl\").\na_test() -> ok.\n";
    ErlangFile fooTests = (ErlangFile) myFixture.addFileToProject("services/foo/test/foo_tests.erl", testText);
    ErlangFile barTests = (ErlangFile) myFixture.addFileToProject("services/bar/test/foo_tests.erl", testText);

    ConfigurationContext fooContext = createContext(function(fooTests, "a_test"), fooTests);
    ConfigurationContext barContext = createContext(function(barTests, "a_test"), barTests);

    RebarEunitConfigurationProducer producer = getProducer();
    ConfigurationFromContext fromContext = producer.createConfigurationFromContext(fooContext);
    assertNotNull(fromContext);
    RebarEunitRunConfiguration configuration = (RebarEunitRunConfiguration) fromContext.getConfiguration();

    assertTrue(producer.isConfigurationFromContext(configuration, fooContext));
    assertFalse(producer.isConfigurationFromContext(configuration, barContext));
  }

  public void testSuitesInDifferentRebarProjectsDeclineRebarAndOfferEunit() {
    useRebar("rebar3");
    myFixture.addFileToProject("services/foo/rebar.config", "{erl_opts, [debug_info]}.\n");
    myFixture.addFileToProject("services/bar/rebar.config", "{erl_opts, [debug_info]}.\n");
    ErlangFile a = (ErlangFile) myFixture.addFileToProject("services/foo/test/a.erl", A);
    ErlangFile b = (ErlangFile) myFixture.addFileToProject("services/bar/test/b.erl", B);
    ConfigurationContext context = createContext(a.getFirstChild(), a, b);

    assertNull(getProducer().createConfigurationFromContext(context));
    assertNotNull(RunConfigurationProducer.getInstance(ErlangUnitRunConfigurationProducer.class).createConfigurationFromContext(context));
  }

  public void testNoConfigurationWithoutElement() {
    useRebar("rebar3");
    ErlangFile a = addRebarProjectFile("a.erl", A);
    RebarEunitRunConfiguration configuration = new RebarEunitRunConfiguration(getProject(), "eunit");
    ConfigurationContext context = createContext(function(a, "a1_test"), a);
    assertFalse(getProducer().setupConfigurationFromContext(configuration, context, new Ref<>()));
  }

  public void testNoConfigurationForDeletedElement() {
    useRebar("rebar3");
    ErlangFile a = addRebarProjectFile("a.erl", A);
    ErlangFunction function = function(a, "a1_test");
    ConfigurationContext context = createContext(function, a);
    WriteCommandAction.runWriteCommandAction(getProject(), function::delete);
    assertFalse(function.isValid());

    RebarEunitConfigurationProducer producer = getProducer();
    RebarEunitRunConfiguration configuration = configuration("eunit --test=a:a1_test", true);
    assertFalse(producer.setupConfigurationFromContext(configuration, context, new Ref<>(function)));
    assertEquals("eunit --test=a:a1_test", configuration.getCommand());
    assertFalse(producer.isConfigurationFromContext(configuration, context));
    // the command computed for the deleted function, so only the validity check makes it false
    assertFalse(producer.isConfigurationFromContext(configuration("eunit --module=a", true), context));
  }

  public void testFactoryIsOfRebarEunitType() {
    assertSame(RebarEunitRunConfigurationType.getInstance(), getProducer().getConfigurationFactory().getType());
  }

  public void testIsConfigurationFromContext() {
    useRebar("rebar3");
    ErlangFile a = addRebarProjectFile("a.erl", A);
    ConfigurationContext context = createContext(function(a, "a1_test"), a);
    RebarEunitConfigurationProducer producer = getProducer();

    assertTrue(producer.isConfigurationFromContext(configuration("eunit --test=a:a1_test", true), context));
    // a configuration saved before rebar3 got its own options
    assertTrue(producer.isConfigurationFromContext(configuration("eunit suites=a tests=a1_test", true), context));
    assertFalse(producer.isConfigurationFromContext(configuration("eunit --test=a:a1_test", false), context));
    assertFalse(producer.isConfigurationFromContext(configuration("eunit --module=a", true), context));
  }

  public void testIsConfigurationFromContextOfOtherSuite() {
    useRebar("rebar3");
    addRebarProjectFile("a.erl", A);
    ErlangFile b = (ErlangFile) myFixture.addFileToProject("b.erl", B);
    ConfigurationContext context = createContext(function(b, "b1_test"), b);
    assertFalse(getProducer().isConfigurationFromContext(configuration("eunit --test=a:a1_test", true), context));
    assertTrue(getProducer().isConfigurationFromContext(configuration("eunit --test=b:b1_test", true), context));
  }

  public void testIsConfigurationFromContextWithoutLocation() {
    useRebar("rebar3");
    MapDataContext dataContext = new MapDataContext();
    dataContext.put(CommonDataKeys.PROJECT, getProject());
    ConfigurationContext context = ConfigurationContext.getFromContext(dataContext, null);
    assertFalse(getProducer().isConfigurationFromContext(configuration("eunit", true), context));
  }

  public void testIsConfigurationFromContextRejectsWhenNoRebarConfig() {
    useRebar("rebar3");
    ErlangFile a = (ErlangFile) myFixture.addFileToProject("a.erl", A);
    ConfigurationContext context = createContext(function(a, "a1_test"), a);
    assertFalse(getProducer().isConfigurationFromContext(configuration("eunit --test=a:a1_test", true), context));
  }

  public void testIsConfigurationFromContextWithModuleBoundConfiguration() {
    useRebar("rebar3");
    ErlangFile a = addRebarProjectFile("a.erl", A);
    ConfigurationContext rootContext = createContext(function(a, "a1_test"), a);
    RebarEunitRunConfiguration configuration = configuration("eunit --test=a:a1_test", true);
    configuration.setModule(getModule());

    assertTrue(getProducer().isConfigurationFromContext(configuration, rootContext));
  }

  public void testIsConfigurationFromContextRejectsModuleBoundConfigurationForNestedRebarProject() {
    useRebar("rebar3");
    myFixture.addFileToProject("services/foo/rebar.config", "{erl_opts, [debug_info]}.\n");
    ErlangFile a = (ErlangFile) myFixture.addFileToProject("services/foo/test/a.erl", A);
    ConfigurationContext nestedContext = createContext(function(a, "a1_test"), a);
    RebarEunitRunConfiguration configuration = configuration("eunit --test=a:a1_test", true);
    configuration.setModule(getModule());

    assertFalse(getProducer().isConfigurationFromContext(configuration, nestedContext));
  }

  public void testIsConfigurationFromContextMatchesModuleLessConfigurationAtProjectBase() throws IOException {
    useRebar("rebar3");
    String basePath = getProject().getBasePath();
    assertNotNull(basePath);
    File baseIo = new File(basePath);
    File rebarConfigIo = new File(baseIo, "rebar.config");
    File testFileIo = new File(baseIo, "a.erl");
    FileUtil.writeToFile(rebarConfigIo, "{erl_opts, [debug_info]}.\n");
    FileUtil.writeToFile(testFileIo, A);
    VirtualFile baseDir = LocalFileSystem.getInstance().refreshAndFindFileByIoFile(baseIo);
    assertNotNull(baseDir);
    VirtualFile testVFile = LocalFileSystem.getInstance().refreshAndFindFileByIoFile(testFileIo);
    assertNotNull(testVFile);
    PsiTestUtil.addContentRoot(getModule(), baseDir);
    try {
      PsiFile psiFile = PsiManager.getInstance(getProject()).findFile(testVFile);
      assertInstanceOf(psiFile, ErlangFile.class);
      ErlangFile a = (ErlangFile) psiFile;
      ConfigurationContext context = createContext(function(a, "a1_test"), a);
      RebarEunitRunConfiguration configuration = configuration("eunit --test=a:a1_test", true);
      assertNull(configuration.getConfigurationModule().getModule());
      assertTrue(getProducer().isConfigurationFromContext(configuration, context));
    }
    finally {
      PsiTestUtil.removeContentEntry(getModule(), baseDir);
      FileUtil.delete(rebarConfigIo);
      FileUtil.delete(testFileIo);
    }
  }

  public void testWorkingDirectoryPreservesTrailingSpace() {
    useRebar("rebar3");
    PsiFile rebarConfig = myFixture.addFileToProject("services/foo /rebar.config", "{erl_opts, [debug_info]}.\n");
    ErlangFile tests = (ErlangFile) myFixture.addFileToProject(
      "services/foo /test/foo_tests.erl",
      "-module(foo_tests).\n-include_lib(\"eunit/include/eunit.hrl\").\na_test() -> ok.\n");
    ConfigurationContext context = createContext(function(tests, "a_test"), tests);

    RebarEunitConfigurationProducer producer = getProducer();
    ConfigurationFromContext fromContext = producer.createConfigurationFromContext(context);
    assertNotNull(fromContext);
    RebarEunitRunConfiguration configuration = (RebarEunitRunConfiguration) fromContext.getConfiguration();
    assertEquals(rebarConfig.getVirtualFile().getParent().getPath(),
                 RebarRunningStateUtil.getWorkingDirectory(configuration));
    assertTrue(producer.isConfigurationFromContext(configuration, context));
  }

  @NotNull
  private RebarEunitRunConfiguration configuration(@NotNull String command, boolean skipDependencies) {
    RebarEunitRunConfiguration configuration = new RebarEunitRunConfiguration(getProject(), "eunit");
    configuration.setCommand(command);
    configuration.setSkipDependencies(skipDependencies);
    return configuration;
  }

  @NotNull
  private RebarEunitRunConfiguration createRebarConfiguration(@NotNull PsiElement element, PsiFile... selected) {
    ConfigurationFromContext fromContext = createConfiguration(element, selected);
    assertNotNull(fromContext);
    return (RebarEunitRunConfiguration) fromContext.getConfiguration();
  }

  @Nullable
  private ConfigurationFromContext createConfiguration(@NotNull PsiElement element, PsiFile... selected) {
    return getProducer().createConfigurationFromContext(createContext(element, selected));
  }

  @NotNull
  private ConfigurationContext createContext(@NotNull PsiElement element, PsiFile... selected) {
    MapDataContext dataContext = new MapDataContext();
    dataContext.put(CommonDataKeys.PROJECT, getProject());
    dataContext.put(PlatformCoreDataKeys.MODULE, getModule());
    dataContext.put(CommonDataKeys.PSI_ELEMENT, element);
    dataContext.put(Location.DATA_KEY, PsiLocation.fromPsiElement(element));
    if (selected.length > 0) {
      VirtualFile[] files = new VirtualFile[selected.length];
      for (int i = 0; i < selected.length; i++) {
        files[i] = selected[i].getVirtualFile();
      }
      dataContext.put(CommonDataKeys.VIRTUAL_FILE_ARRAY, files);
    }
    return ConfigurationContext.getFromContext(dataContext, null);
  }

  @NotNull
  private static RebarEunitConfigurationProducer getProducer() {
    return RunConfigurationProducer.getInstance(RebarEunitConfigurationProducer.class);
  }

  @NotNull
  private static ErlangFunction function(@NotNull ErlangFile file, @NotNull String name) {
    ErlangFunction function = null;
    for (ErlangFunction f : file.getFunctions()) {
      if (name.equals(f.getName())) function = f;
    }
    assertNotNull(function);
    return function;
  }

  @NotNull
  private ErlangFile addRebarProjectFile(@NotNull String name, @NotNull String text) {
    myFixture.addFileToProject("rebar.config", "{erl_opts, [debug_info]}.\n");
    PsiFile file = myFixture.addFileToProject(name, text);
    assertInstanceOf(file, ErlangFile.class);
    return (ErlangFile) file;
  }

  private void useRebar(String rebarName) {
    RebarSettings rebarSettings = RebarSettings.getInstance(getProject());
    String oldRebarPath = rebarSettings.getRebarPath();
    rebarSettings.setRebarPath(rebarName.isEmpty() ? "" : "/opt/rebar/" + rebarName);
    Disposer.register(getTestRootDisposable(), () -> rebarSettings.setRebarPath(oldRebarPath));
  }
}
