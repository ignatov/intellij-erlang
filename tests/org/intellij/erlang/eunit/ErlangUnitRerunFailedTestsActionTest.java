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

package org.intellij.erlang.eunit;

import com.intellij.execution.Executor;
import com.intellij.execution.configuration.EnvironmentVariablesData;
import com.intellij.execution.configurations.GeneralCommandLine;
import com.intellij.execution.configurations.ModuleRunProfile;
import com.intellij.execution.configurations.RunProfileState;
import com.intellij.execution.configurations.WrappingRunConfiguration;
import com.intellij.execution.executors.DefaultRunExecutor;
import com.intellij.execution.runners.ExecutionEnvironment;
import com.intellij.execution.runners.ExecutionEnvironmentBuilder;
import com.intellij.execution.testframework.Filter;
import com.intellij.execution.testframework.TestConsoleProperties;
import com.intellij.execution.testframework.TestFrameworkRunningModel;
import com.intellij.execution.testframework.sm.runner.SMTestProxy;
import com.intellij.execution.testframework.ui.BaseTestsOutputConsoleView;
import com.intellij.execution.ui.ConsoleView;
import com.intellij.notification.Notification;
import com.intellij.notification.Notifications;
import com.intellij.openapi.ui.ComponentContainer;
import com.intellij.openapi.util.Disposer;
import com.intellij.psi.search.GlobalSearchScope;
import com.intellij.testFramework.PlatformTestUtil;
import com.intellij.testFramework.fixtures.BasePlatformTestCase;
import org.intellij.erlang.psi.ErlangFunction;
import org.jetbrains.annotations.NotNull;

import javax.swing.*;
import java.io.File;
import java.lang.reflect.Proxy;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

public class ErlangUnitRerunFailedTestsActionTest extends BasePlatformTestCase {
  public void testRerunKeepsEnvironment() {
    EnvironmentVariablesData envData = EnvironmentVariablesData.create(Map.of("ERL_LIBS", "/opt/x"), false);
    ErlangUnitRunConfiguration original =
      new ErlangUnitRunConfiguration(getProject(), "eunit", ErlangUnitRunConfigurationType.getInstance());
    original.setEnvData(envData);

    ErlangUnitRunConfiguration rerun =
      ErlangUnitRerunFailedTestsAction.createRerunConfiguration(original, Set.of("sample_tests:failing_test"));

    assertEquals(envData, rerun.getEnvData());
    assertEquals(envData, new ErlangUnitRunningState(null, getModule(), rerun).getEnvData());
    assertEquals(ErlangUnitRunConfiguration.ErlangUnitRunConfigurationKind.FUNCTION, rerun.getConfigData().getKind());
    assertEquals(Set.of("sample_tests:failing_test"), rerun.getConfigData().getFunctionNames());
  }

  public void testRerunKeepsWorkDirectory() {
    ErlangUnitRunConfiguration original =
      new ErlangUnitRunConfiguration(getProject(), "eunit", ErlangUnitRunConfigurationType.getInstance());
    original.setWorkDirectory("/tmp/wd");

    ErlangUnitRunConfiguration rerun =
      ErlangUnitRerunFailedTestsAction.createRerunConfiguration(original, Set.of("sample_tests:failing_test"));

    ErlangUnitRunningState state = new ErlangUnitRunningState(null, getModule(), rerun);
    GeneralCommandLine commandLine = new GeneralCommandLine();
    state.setWorkDirectory(commandLine);

    assertEquals("/tmp/wd", state.getWorkDirectory());
    assertEquals(new File("/tmp/wd"), commandLine.getWorkDirectory());
  }

  public void testRerunGeneratorTests() {
    myFixture.configureByText("g_tests.erl", """
      -module(g_tests).
      -include_lib("eunit/include/eunit.hrl").
      plain_test() -> ok.
      gen_test_() -> [?_assert(true),
        ?_assertEqual(1, 2)].
      fixture_test_() -> {setup, fun() -> ok end,
        fun(_) -> [?_assertEqual(1, helper())] end}.
      helper() -> [?_assert(false)].
      """);

    SMTestProxy suite = new SMTestProxy("g_tests", true, ErlangUnitRunConfigurationType.PROTOCOL + "://g_tests");
    suite.setLocator(ErlangTestLocationProvider.INSTANCE);
    suite.addChild(failedTest("-gen_test_/0-fun-1-", "g_tests:-gen_test_/0-fun-1-:5"));
    List<SMTestProxy> failedTests = List.of(
      failedTest("-gen_test_/0-fun-1-", "g_tests:-gen_test_/0-fun-1-:5"),
      failedTest("plain_test", "g_tests:plain_test:-1"),
      failedTest("-fixture_test_/0-fun-1-", "g_tests:-fixture_test_/0-fun-1-:7"),
      failedTest("-helper/0-fun-0-", "g_tests:-helper/0-fun-0-:8"),
      suite);

    List<Notification> notifications = collectNotifications();
    assertEquals(List.of("g_tests:gen_test_", "g_tests:plain_test", "g_tests:fixture_test_"),
                 List.copyOf(ErlangUnitRerunFailedTestsAction.collectTestsToRerun(getProject(), failedTests)));
    assertNotification(notifications, "Some failed tests cannot be rerun", "-helper/0-fun-0-");
  }

  // the file was edited after the run, so the reported line 5 is no longer in gen_test_
  public void testRerunGeneratorNamedInLocationAfterEdit() {
    myFixture.configureByText("p_tests.erl", """
      -module(p_tests).
      -include_lib("eunit/include/eunit.hrl").
      plain_test() ->
        A = 1,
        A = 2.
      -export([x/0]).
      x() -> ok.
      gen_test_() -> [?_assert(true),
        ?_assertEqual(1, 2)].
      """);

    assertEquals(Set.of("p_tests:gen_test_"), ErlangUnitRerunFailedTestsAction.collectTestsToRerun(getProject(), List.of(
      failedTest("-gen_test_/0-fun-1-", "p_tests:-gen_test_/0-fun-1-:5"))));
    assertEquals(Set.of("p_tests:gen_test_"), ErlangUnitRerunFailedTestsAction.collectTestsToRerun(getProject(), List.of(
      failedTest("-gen_test_/0-fun-1-", "p_tests:-gen_test_/0-fun-1-:6"))));
  }

  // a test made by a fixture instantiator of arity 1 has no zero-arity test function to rerun
  public void testRerunReportsTestsThatCannotBeRerun() {
    configureFixtureModule();

    List<Notification> notifications = collectNotifications();
    Set<String> tests = ErlangUnitRerunFailedTestsAction.collectTestsToRerun(getProject(), List.of(
      failedTest("plain_test", "q_tests:plain_test:-1"),
      failedTest("-inst_a/1-fun-1-", "q_tests:-inst_a/1-fun-1-:6")));

    assertEquals(Set.of("q_tests:plain_test"), tests);
    assertNotification(notifications, "Some failed tests cannot be rerun", "-inst_a/1-fun-1-");
  }

  public void testRerunWithNothingToRerunNotifiesAndRunsNothing() {
    configureFixtureModule();

    List<Notification> notifications = collectNotifications();
    Set<String> tests = ErlangUnitRerunFailedTestsAction.collectTestsToRerun(getProject(), List.of(
      failedTest("-inst_a/1-fun-1-", "q_tests:-inst_a/1-fun-1-:6")));

    assertNull(tests);
    assertNotification(notifications, "Failed tests cannot be rerun", "-inst_a/1-fun-1-");
  }

  public void testRerunQuotesFunctionNames() throws Exception {
    configureFixtureModule();

    Set<String> tests = ErlangUnitRerunFailedTestsAction.collectTestsToRerun(getProject(), List.of(
      failedTest("-quo-ted_test_/0-fun-1-", "q_tests:-quo-ted_test_/0-fun-1-:7"),
      failedTest("plain_test", "q_tests:plain_test:-1")));
    assertNotNull(tests);
    ErlangUnitRunConfiguration original =
      new ErlangUnitRunConfiguration(getProject(), "eunit", ErlangUnitRunConfigurationType.getInstance());
    ErlangUnitRunConfiguration rerun = ErlangUnitRerunFailedTestsAction.createRerunConfiguration(original, tests);

    assertEquals("[{\"module 'q_tests'\", [{generator, fun q_tests:'quo-ted_test_'/0}, fun q_tests:plain_test/0]}]",
                 new ErlangUnitRunningState(null, getModule(), rerun).getEntryPoint().getArgsList().get(0));
  }

  public void testFilterAcceptsFailedAndInterruptedTestsOnly() {
    Filter filter = createAction().getFilter(getProject(), GlobalSearchScope.allScope(getProject()));

    SMTestProxy passed = startedTest("passed");
    passed.setFinished();
    SMTestProxy failed = startedTest("failed");
    failed.setTestFailed("assertion failed", null, false);
    SMTestProxy error = startedTest("error");
    error.setTestFailed("badarg", null, true);
    SMTestProxy ignored = startedTest("ignored");
    ignored.setTestIgnored("skipped", null);
    SMTestProxy terminated = startedTest("terminated");
    terminated.setTerminated();

    assertFalse(filter.shouldAccept(passed));
    assertTrue(filter.shouldAccept(failed));
    assertTrue(filter.shouldAccept(error));
    assertFalse(filter.shouldAccept(ignored));
    assertTrue(filter.shouldAccept(terminated));
  }

  public void testRunProfileWithoutModelIsNull() {
    assertNull(createAction().getRunProfile(createEnvironment(createModuleConfiguration())));
  }

  public void testRunProfileWithNothingToRerunIsNull() {
    configureFixtureModule();
    ErlangUnitRunConfiguration configuration = createModuleConfiguration();
    ErlangUnitRerunFailedTestsAction action = createAction();
    SMTestProxy instantiated = failedTest("-inst_a/1-fun-1-", "q_tests:-inst_a/1-fun-1-:6");
    instantiated.setStarted();
    instantiated.setTestFailed("badmatch", null, false);
    action.setModel(createModel(configuration, suiteOf(instantiated)));

    List<Notification> notifications = collectNotifications();
    assertNull(action.getRunProfile(createEnvironment(configuration)));
    assertNotification(notifications, "Failed tests cannot be rerun", "-inst_a/1-fun-1-");
  }

  public void testRunProfileRerunsFailedTestsOfModel() throws Exception {
    configureFixtureModule();
    ErlangUnitRunConfiguration configuration = createModuleConfiguration();
    ErlangUnitRerunFailedTestsAction action = createAction();
    SMTestProxy failed = failedTest("plain_test", "q_tests:plain_test:-1");
    failed.setStarted();
    failed.setTestFailed("badmatch", null, false);
    SMTestProxy passed = failedTest("-quo-ted_test_/0-fun-1-", "q_tests:-quo-ted_test_/0-fun-1-:7");
    passed.setStarted();
    passed.setFinished();
    action.setModel(createModel(configuration, suiteOf(failed, passed)));
    ExecutionEnvironment environment = createEnvironment(configuration);

    ModuleRunProfile profile = action.getRunProfile(environment);

    assertNotNull(profile);
    assertSame(configuration, assertInstanceOf(profile, WrappingRunConfiguration.class).getPeer());
    assertSameElements(profile.getModules(), getModule());
    RunProfileState state = profile.getState(DefaultRunExecutor.getRunExecutorInstance(), environment);
    assertInstanceOf(state, ErlangUnitRunningState.class);
    ErlangUnitRunningState runningState = (ErlangUnitRunningState)state;
    assertSame(getModule(), runningState.getModule());
    assertEquals("[{\"module 'q_tests'\", [fun q_tests:plain_test/0]}]",
                 runningState.getEntryPoint().getArgsList().get(0));
  }

  public void testRerunOfRerunKeepsModule() throws Exception {
    configureFixtureModule();
    Executor executor = DefaultRunExecutor.getRunExecutorInstance();
    ErlangUnitRunConfiguration configuration = createModuleConfiguration();

    ErlangUnitRerunFailedTestsAction firstAction = createAction();
    SMTestProxy firstFailed = failedTest("plain_test", "q_tests:plain_test:-1");
    firstFailed.setStarted();
    firstFailed.setTestFailed("badmatch", null, false);
    firstAction.setModel(createModel(configuration, suiteOf(firstFailed)));
    ExecutionEnvironment firstEnv = createEnvironment(configuration);

    ModuleRunProfile firstProfile = firstAction.getRunProfile(firstEnv);
    assertNotNull(firstProfile);
    ErlangUnitRunningState firstState =
      assertInstanceOf(firstProfile.getState(executor, firstEnv), ErlangUnitRunningState.class);

    ConsoleView consoleView = firstState.createConsoleView(executor);
    Disposer.register(getTestRootDisposable(), consoleView);
    ErlangUnitRunConfiguration rerunConfiguration = assertInstanceOf(
      ((BaseTestsOutputConsoleView)consoleView).getProperties().getConfiguration(),
      ErlangUnitRunConfiguration.class);

    ErlangUnitRerunFailedTestsAction secondAction = createAction();
    SMTestProxy secondFailed = failedTest("plain_test", "q_tests:plain_test:-1");
    secondFailed.setStarted();
    secondFailed.setTestFailed("badmatch", null, false);
    secondAction.setModel(createModel(rerunConfiguration, suiteOf(secondFailed)));
    ExecutionEnvironment secondEnv = createEnvironment(rerunConfiguration);

    ModuleRunProfile secondProfile = secondAction.getRunProfile(secondEnv);
    assertNotNull(secondProfile);
    ErlangUnitRunningState secondState =
      assertInstanceOf(secondProfile.getState(executor, secondEnv), ErlangUnitRunningState.class);
    assertSameElements(secondProfile.getModules(), getModule());
    assertSame(getModule(), secondState.getModule());
    assertEquals("[{\"module 'q_tests'\", [fun q_tests:plain_test/0]}]",
                 secondState.getEntryPoint().getArgsList().get(0));
  }

  public void testRunProfileWithoutModuleReturnsNullState() throws Exception {
    configureFixtureModule();
    ErlangUnitRunConfiguration configuration =
      new ErlangUnitRunConfiguration(getProject(), "eunit", ErlangUnitRunConfigurationType.getInstance());
    ErlangUnitRerunFailedTestsAction action = createAction();
    SMTestProxy failed = failedTest("plain_test", "q_tests:plain_test:-1");
    failed.setStarted();
    failed.setTestFailed("badmatch", null, false);
    action.setModel(createModel(configuration, suiteOf(failed)));
    ExecutionEnvironment environment = createEnvironment(configuration);

    ModuleRunProfile profile = action.getRunProfile(environment);

    assertNotNull(profile);
    assertEmpty(profile.getModules());
    assertNull(profile.getState(DefaultRunExecutor.getRunExecutorInstance(), environment));
  }

  public void testFailedTestsOfOneFunctionRerunItOnce() {
    configureFixtureModule();

    List<String> testsNotRerun = new ArrayList<>();
    List<ErlangFunction> functions = ErlangUnitRerunFailedTestsAction.findTestFunctionsToRerun(getProject(), List.of(
      failedTest("plain_test", "q_tests:plain_test:-1"),
      failedTest("-quo-ted_test_/0-fun-1-", "q_tests:-quo-ted_test_/0-fun-1-:7"),
      failedTest("plain_test", "q_tests:plain_test:-1")), testsNotRerun);

    assertEquals(List.of("plain_test", "quo-ted_test_"), functions.stream().map(ErlangFunction::getName).toList());
    assertEmpty(testsNotRerun);
  }

  public void testNotifyWithoutTestNames() {
    List<Notification> notifications = collectNotifications();
    ErlangUnitRerunFailedTestsAction.notifyTestsNotRerun(getProject(), List.of(), true);

    assertNotification(notifications, "Failed tests cannot be rerun", "");
    assertEquals("No test or generator function was found for the failed tests.", notifications.get(0).getContent());
  }

  public void testNotifyShowsFirstThreeTestNames() {
    List<Notification> notifications = collectNotifications();
    ErlangUnitRerunFailedTestsAction.notifyTestsNotRerun(getProject(), List.of("<a>", "b", "c", "d", "e"), false);

    assertNotification(notifications, "Some failed tests cannot be rerun", "");
    assertEquals("No test or generator function was found for &lt;a&gt;, b, c and 2 more.",
                 notifications.get(0).getContent());
  }

  private ErlangUnitRerunFailedTestsAction createAction() {
    return new ErlangUnitRerunFailedTestsAction(new ComponentContainer() {
      private final JPanel myPanel = new JPanel();

      @Override
      public @NotNull JComponent getComponent() {
        return myPanel;
      }

      @Override
      public JComponent getPreferredFocusableComponent() {
        return myPanel;
      }

      @Override
      public void dispose() {
      }
    });
  }

  private ErlangUnitRunConfiguration createModuleConfiguration() {
    ErlangUnitRunConfiguration configuration =
      new ErlangUnitRunConfiguration(getProject(), "eunit", ErlangUnitRunConfigurationType.getInstance());
    configuration.setModule(getModule());
    return configuration;
  }

  private ExecutionEnvironment createEnvironment(ErlangUnitRunConfiguration configuration) {
    return new ExecutionEnvironmentBuilder(getProject(), DefaultRunExecutor.getRunExecutorInstance())
      .runProfile(configuration)
      .build();
  }

  private TestFrameworkRunningModel createModel(ErlangUnitRunConfiguration configuration, SMTestProxy root) {
    Executor executor = DefaultRunExecutor.getRunExecutorInstance();
    TestConsoleProperties properties = new ErlangTestConsoleProperties(configuration, executor);
    Disposer.register(getTestRootDisposable(), properties);
    return (TestFrameworkRunningModel)Proxy.newProxyInstance(
      getClass().getClassLoader(), new Class<?>[]{TestFrameworkRunningModel.class}, (proxy, method, args) -> switch (method.getName()) {
        case "getProperties" -> properties;
        case "getRoot" -> root;
        case "isRunning", "hasTestSuites" -> false;
        default -> null;
      });
  }

  private static SMTestProxy suiteOf(SMTestProxy... tests) {
    SMTestProxy suite = new SMTestProxy("q_tests", true, ErlangUnitRunConfigurationType.PROTOCOL + "://q_tests");
    suite.setLocator(ErlangTestLocationProvider.INSTANCE);
    for (SMTestProxy test : tests) {
      suite.addChild(test);
    }
    return suite;
  }

  private static SMTestProxy startedTest(String name) {
    SMTestProxy proxy = new SMTestProxy(name, false, null);
    proxy.setStarted();
    return proxy;
  }

  private void configureFixtureModule() {
    myFixture.configureByText("q_tests.erl", """
      -module(q_tests).
      -include_lib("eunit/include/eunit.hrl").
      plain_test() -> 1 = 2.
      fe_test_() -> {foreach, fun() -> ok end, fun(_) -> ok end, [fun inst_a/1]}.
      inst_a(_) ->
        ?_assertEqual(1, 2).
      'quo-ted_test_'() -> [?_assert(false)].
      """);
  }

  private List<Notification> collectNotifications() {
    List<Notification> notifications = new ArrayList<>();
    getProject().getMessageBus().connect(getTestRootDisposable()).subscribe(Notifications.TOPIC, new Notifications() {
      @Override
      public void notify(@NotNull Notification notification) {
        notifications.add(notification);
      }
    });
    return notifications;
  }

  private static void assertNotification(List<Notification> notifications, String title, String testName) {
    PlatformTestUtil.dispatchAllEventsInIdeEventQueue();
    assertEquals(1, notifications.size());
    assertEquals(title, notifications.get(0).getTitle());
    assertTrue(notifications.get(0).getContent(), notifications.get(0).getContent().contains(testName));
  }

  private static SMTestProxy failedTest(String name, String location) {
    SMTestProxy proxy = new SMTestProxy(name, false, ErlangUnitRunConfigurationType.PROTOCOL + "://" + location);
    proxy.setLocator(ErlangTestLocationProvider.INSTANCE);
    return proxy;
  }
}
