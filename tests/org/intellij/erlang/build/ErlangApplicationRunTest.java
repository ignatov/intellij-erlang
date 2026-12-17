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
    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(myProject, "main.main", ErlangApplicationRunConfigurationType.getInstance());
    configuration.setModule(myModule);
    configuration.setModuleAndFunction("main main");
    configuration.setWorkDirectory(workDir.getPath());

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

    String text;
    synchronized (output) {
      text = output.toString();
    }
    File crashDump = new File(workDir, "erl_crash.dump");
    assertFalse("Expected no erl_crash.dump in working directory (size=" + crashDump.length() + "); output:\n" + text,
                crashDump.exists());
  }
}
