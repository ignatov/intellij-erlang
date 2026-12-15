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

import com.ericsson.otp.erlang.OtpErlangObject;
import com.ericsson.otp.erlang.OtpErlangPid;
import com.intellij.execution.Executor;
import com.intellij.execution.configurations.GeneralCommandLine;
import com.intellij.execution.executors.DefaultDebugExecutor;
import com.intellij.execution.process.OSProcessHandler;
import com.intellij.execution.process.ProcessAdapter;
import com.intellij.execution.process.ProcessEvent;
import com.intellij.execution.process.ProcessOutputTypes;
import com.intellij.execution.runners.ExecutionEnvironment;
import com.intellij.execution.runners.ExecutionEnvironmentBuilder;
import com.intellij.openapi.util.Key;
import com.intellij.openapi.vfs.VirtualFile;
import org.intellij.erlang.application.ErlangApplicationConfiguration;
import org.intellij.erlang.application.ErlangApplicationRunConfigurationType;
import org.intellij.erlang.application.ErlangApplicationRunningState;
import org.intellij.erlang.debugger.node.ErlangDebuggerEventListener;
import org.intellij.erlang.debugger.node.ErlangDebuggerNode;
import org.intellij.erlang.debugger.node.ErlangProcessSnapshot;
import org.intellij.erlang.runconfig.ErlangRunningState;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.jetbrains.annotations.NotNull;

import java.io.File;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

/**
 * Debugs an Erlang Application run configuration with invalid function arguments using the plugin's debugger node
 * and a real Erlang SDK, as ErlangXDebugProcess does.
 */
public class ErlangDebugArgumentsTest extends ErlangCompilationTestBase {
  // #2275: unparsable function arguments end the debug session silently instead of reporting the error.
  public void testUnparsableArgumentsAreReported() throws Exception {
    VirtualFile source = addSourceFile(myModule, "m.erl", """
      -module(m).
      -export([f/1]).
      f(X) -> io:format("~p~n", [X]).
      """);
    compileAndAssertOutput(false);

    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(myProject, "m", ErlangApplicationRunConfigurationType.getInstance());
    configuration.setModule(myModule);
    configuration.setModuleAndFunction("m f");
    configuration.setParams("foo(");
    Executor executor = DefaultDebugExecutor.getDebugExecutorInstance();
    ExecutionEnvironment environment = ExecutionEnvironmentBuilder.create(executor, configuration).build();
    ErlangApplicationRunningState state = configuration.getState(executor, environment);
    assertNotNull(state);

    List<String> events = new CopyOnWriteArrayList<>();
    List<String> errors = new CopyOnWriteArrayList<>();
    CountDownLatch stopped = new CountDownLatch(1);
    ErlangDebuggerNode debuggerNode = new ErlangDebuggerNode(new RecordingListener(events, errors, stopped));
    debuggerNode.interpretModules(List.of(source.getPath()));
    ErlangRunningState.ErlangEntryPoint entryPoint = state.getDebugEntryPoint();
    debuggerNode.runDebugger(entryPoint.getModuleName(), entryPoint.getFunctionName(), entryPoint.getArgsList());

    String beams = ErlangSdkType.getRelease(myModule).getBundledBeamDirectory();
    GeneralCommandLine commandLine = new GeneralCommandLine();
    state.setExePath(commandLine);
    commandLine.addParameters("-pa", new File("resources/debugger/beams/" + beams).getAbsolutePath());
    commandLine.addParameters(state.getModulesCodePath());
    commandLine.addParameters("-run", "debugnode", "main", String.valueOf(debuggerNode.getLocalDebuggerPort()));
    state.setNoShellMode(commandLine);
    state.setStopErlang(commandLine);

    OSProcessHandler processHandler = new OSProcessHandler(commandLine);
    StringBuilder output = new StringBuilder();
    processHandler.addProcessListener(new ProcessAdapter() {
      @Override
      public void onTextAvailable(@NotNull ProcessEvent event, @NotNull Key outputType) {
        if (outputType == ProcessOutputTypes.SYSTEM) return;
        synchronized (output) {
          output.append(event.getText());
        }
      }
    });
    processHandler.startNotify();
    try {
      assertTrue("the debugged Erlang process did not finish in time", processHandler.waitFor(TimeUnit.SECONDS.toMillis(60)));
      assertTrue("the debugger node did not stop in time", stopped.await(30, TimeUnit.SECONDS));
    }
    finally {
      processHandler.destroyProcess();
      debuggerNode.stop();
    }

    String text;
    synchronized (output) {
      text = output.toString().trim();
    }
    assertTrue("expected debuggerStarted before stopping, got: " + events, events.contains("debuggerStarted"));
    assertTrue("expected an error report in process output or debugger events for unparsable arguments, " +
               "but output was empty and events were " + events,
               !text.isEmpty() || !errors.isEmpty());
  }

  private static class RecordingListener implements ErlangDebuggerEventListener {
    private final List<String> myEvents;
    private final List<String> myErrors;
    private final CountDownLatch myStopped;

    RecordingListener(@NotNull List<String> events, @NotNull List<String> errors, @NotNull CountDownLatch stopped) {
      myEvents = events;
      myErrors = errors;
      myStopped = stopped;
    }

    @Override
    public void debuggerStarted() {
      myEvents.add("debuggerStarted");
    }

    @Override
    public void failedToInterpretModules(String nodeName, List<String> modules) {
      myEvents.add("failedToInterpretModules:" + modules);
      myErrors.add("failedToInterpretModules:" + modules);
    }

    @Override
    public void failedToDebugRemoteNode(String nodeName, String error) {
      myEvents.add("failedToDebugRemoteNode:" + error);
      myErrors.add("failedToDebugRemoteNode:" + error);
    }

    @Override
    public void unknownMessage(String messageText) {
      myEvents.add("unknownMessage:" + messageText);
    }

    @Override
    public void failedToReceiveMessage(String error) {
      myEvents.add("failedToReceiveMessage:" + error);
      myErrors.add("failedToReceiveMessage:" + error);
    }

    @Override
    public void failedToSetBreakpoint(String module, int line, String errorMessage) {
      myEvents.add("failedToSetBreakpoint:" + errorMessage);
      myErrors.add("failedToSetBreakpoint:" + errorMessage);
    }

    @Override
    public void breakpointIsSet(String module, int line) {
      myEvents.add("breakpointIsSet");
    }

    @Override
    public void breakpointReached(OtpErlangPid pid, List<ErlangProcessSnapshot> snapshots) {
      myEvents.add("breakpointReached");
    }

    @Override
    public void debuggerStopped() {
      myEvents.add("debuggerStopped");
      myStopped.countDown();
    }

    @Override
    public void handleEvaluationResponse(OtpErlangObject response) {
      myEvents.add("handleEvaluationResponse");
    }

    @Override
    public void evaluationFailed(String errorMessage) {
      myEvents.add("evaluationFailed:" + errorMessage);
      myErrors.add("evaluationFailed:" + errorMessage);
    }
  }
}
