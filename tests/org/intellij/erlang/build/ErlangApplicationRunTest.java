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

package org.intellij.erlang.build;

import com.intellij.execution.ExecutionResult;
import com.intellij.execution.Executor;
import com.intellij.execution.configuration.EnvironmentVariablesData;
import com.intellij.execution.executors.DefaultRunExecutor;
import com.intellij.execution.process.ProcessAdapter;
import com.intellij.execution.process.ProcessEvent;
import com.intellij.execution.process.ProcessHandler;
import com.intellij.execution.runners.ExecutionEnvironment;
import com.intellij.execution.runners.ExecutionEnvironmentBuilder;
import com.intellij.execution.runners.ProgramRunner;
import com.intellij.openapi.util.Disposer;
import com.intellij.openapi.util.Key;
import com.intellij.openapi.util.io.FileUtil;
import org.intellij.erlang.application.ErlangApplicationConfiguration;
import org.intellij.erlang.application.ErlangApplicationRunConfigurationType;
import org.intellij.erlang.application.ErlangApplicationRunningState;
import org.jetbrains.annotations.NotNull;

import java.io.File;
import java.util.HashMap;
import java.util.Map;

/**
 * Runs an Erlang Application run configuration through the plugin with the real Erlang SDK.
 */
public class ErlangApplicationRunTest extends ErlangCompilationTestBase {
  private static final long TIMEOUT_MS = 60_000;

  public void testFailingEntryFunctionLeavesNoCrashDump() throws Exception {
    addSourceFile(myModule, "main.erl", """
      -module(main).
      -export([main/0]).
      main() -> erlang:error(not_implemented).
      """);
    compileAndAssertOutput(false);

    File workDir = FileUtil.createTempDirectory("erlang-app-run", null, true);
    String text = runApplication("main main", workDir, isolatedEnvironment(Map.of()));
    assertTrue("Expected error reason in output:\n" + text, text.contains("not_implemented"));
    File crashDump = new File(workDir, "erl_crash.dump");
    assertFalse("Expected no erl_crash.dump in working directory (size=" + crashDump.length() + "); output:\n" + text,
                crashDump.exists());
  }

  public void testThrowAndExitLeaveNoCrashDump() throws Exception {
    addSourceFile(myModule, "main.erl", """
      -module(main).
      -export([do_throw/0, do_exit/0]).
      do_throw() -> throw(oops).
      do_exit() -> exit(bye).
      """);
    compileAndAssertOutput(false);

    File workDir = FileUtil.createTempDirectory("erlang-app-run", null, true);
    String throwOutput = runApplication("main do_throw", workDir, isolatedEnvironment(Map.of()));
    assertTrue("Expected throw reason in output:\n" + throwOutput, throwOutput.contains("oops"));
    assertFalse("Expected no erl_crash.dump after throw", new File(workDir, "erl_crash.dump").exists());

    String exitOutput = runApplication("main do_exit", workDir, isolatedEnvironment(Map.of()));
    assertTrue("Expected exit reason in output:\n" + exitOutput, exitOutput.contains("bye"));
    assertFalse("Expected no erl_crash.dump after exit", new File(workDir, "erl_crash.dump").exists());
  }

  public void testExplicitCrashDumpPathIsRespected() throws Exception {
    addSourceFile(myModule, "main.erl", """
      -module(main).
      -export([main/0]).
      main() -> erlang:error(boom).
      """);
    compileAndAssertOutput(false);

    File workDir = FileUtil.createTempDirectory("erlang-app-run", null, true);
    File customDump = new File(workDir, "custom.dump");
    EnvironmentVariablesData envData = isolatedEnvironment(Map.of("ERL_CRASH_DUMP", customDump.getPath()));
    String text = runApplication("main main", workDir, envData);
    assertTrue("Expected custom crash dump to be written; output:\n" + text, customDump.isFile() && customDump.length() > 0);
  }

  @NotNull
  private static EnvironmentVariablesData isolatedEnvironment(@NotNull Map<String, String> extra) {
    Map<String, String> env = new HashMap<>(System.getenv());
    env.keySet().removeIf(name -> "ERL_CRASH_DUMP".equalsIgnoreCase(name) || "ERL_CRASH_DUMP_BYTES".equalsIgnoreCase(name));
    env.putAll(extra);
    return EnvironmentVariablesData.create(env, false);
  }

  @NotNull
  private String runApplication(@NotNull String moduleAndFunction,
                                @NotNull File workDir,
                                @NotNull EnvironmentVariablesData envData) throws Exception {
    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(myProject, moduleAndFunction, ErlangApplicationRunConfigurationType.getInstance());
    configuration.setModule(myModule);
    configuration.setModuleAndFunction(moduleAndFunction);
    configuration.setWorkDirectory(workDir.getPath());
    configuration.setEnvData(envData);

    Executor executor = DefaultRunExecutor.getRunExecutorInstance();
    ExecutionEnvironment environment = ExecutionEnvironmentBuilder.create(executor, configuration).build();
    ProgramRunner<?> runner = environment.getRunner();
    ErlangApplicationRunningState state = configuration.getState(executor, environment);
    assertNotNull(state);

    ExecutionResult result = state.execute(executor, runner);
    assertNotNull(result);
    if (result.getExecutionConsole() != null) {
      Disposer.register(getTestRootDisposable(), result.getExecutionConsole());
    }

    ProcessHandler processHandler = result.getProcessHandler();
    StringBuilder output = new StringBuilder();
    processHandler.addProcessListener(new ProcessAdapter() {
      @Override
      public void onTextAvailable(@NotNull ProcessEvent event, @NotNull Key outputType) {
        synchronized (output) {
          output.append(event.getText());
        }
      }
    });
    processHandler.startNotify();
    assertTrue("Erlang application did not finish in time", processHandler.waitFor(TIMEOUT_MS));

    synchronized (output) {
      return output.toString();
    }
  }
}
