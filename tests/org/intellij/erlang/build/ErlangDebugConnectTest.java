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
import com.intellij.execution.configurations.GeneralCommandLine;
import com.intellij.execution.process.OSProcessHandler;
import com.intellij.execution.process.ProcessEvent;
import com.intellij.execution.process.ProcessListener;
import com.intellij.openapi.util.Key;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.testFramework.fixtures.BasePlatformTestCase;
import org.intellij.erlang.debugger.node.ErlangDebuggerEventListener;
import org.intellij.erlang.debugger.node.ErlangDebuggerNode;
import org.intellij.erlang.debugger.node.ErlangProcessSnapshot;
import org.intellij.erlang.jps.model.JpsErlangSdkType;
import org.jetbrains.annotations.NotNull;

import java.io.File;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

/**
 * Checks that debugnode connects to ErlangDebuggerNode even when the machine's host name resolves to another address.
 * Needs the Erlang SDK from the erlang.sdk.path system property, so it runs in testCompilation.
 */
public class ErlangDebugConnectTest extends BasePlatformTestCase {
  private File myTempDir;
  private String mySdkPath;

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    mySdkPath = JpsErlangSdkType.getTestsSdkPath();
    myTempDir = FileUtil.createTempDirectory("debug_connect", null);
  }

  @Override
  protected void tearDown() throws Exception {
    try {
      FileUtil.delete(myTempDir);
    }
    finally {
      super.tearDown();
    }
  }

  // #2276: debugnode resolves inet:gethostname() instead of connecting to loopback, so debugging hangs or fails
  // with econnrefused when the machine's host name points to another address.
  public void testDebugNodeConnectsWhenHostNameResolvesElsewhere() throws Exception {
    String[] hostAndOtp = run(List.of(
      erl(), "-noshell", "-eval",
      "{ok, Host} = inet:gethostname(), io:format('~s ~s~n', [Host, erlang:system_info(otp_release)]), halt()."
    )).split("\\s+");
    String hostName = hostAndOtp[0];
    String beams = Integer.parseInt(hostAndOtp[1]) >= 27 ? "otp_27_plus" : "otp_pre_27";

    File inetrc = new File(myTempDir, "inetrc");
    FileUtil.writeToFile(inetrc, "{lookup, [file]}.\n{host, {192, 0, 2, 1}, [\"" + hostName + "\"]}.\n");

    CountDownLatch started = new CountDownLatch(1);
    ErlangDebuggerNode debuggerNode = new ErlangDebuggerNode(new StartedListener(started));

    GeneralCommandLine commandLine = new GeneralCommandLine(erl())
      .withEnvironment("ERL_INETRC", inetrc.getAbsolutePath())
      .withParameters(
        "-pa", new File("resources/debugger/beams/" + beams).getAbsolutePath(),
        "-run", "debugnode", "main", String.valueOf(debuggerNode.getLocalDebuggerPort()),
        "-noshell", "-s", "init", "stop"
      );

    OSProcessHandler processHandler = new OSProcessHandler(commandLine);
    StringBuilder output = new StringBuilder();
    processHandler.addProcessListener(new ProcessListener() {
      @Override
      public void onTextAvailable(@NotNull ProcessEvent event, @NotNull Key outputType) {
        synchronized (output) {
          output.append(event.getText());
        }
      }
    });
    processHandler.startNotify();

    boolean connected;
    try {
      connected = started.await(10, TimeUnit.SECONDS);
    }
    finally {
      processHandler.destroyProcess();
      debuggerNode.stop();
    }

    String text;
    synchronized (output) {
      text = output.toString().trim();
    }
    assertTrue("debugnode did not connect when host name '" + hostName + "' resolved to 192.0.2.1; output: " + text,
               connected);
  }

  private String erl() {
    return JpsErlangSdkType.getByteCodeInterpreterExecutable(mySdkPath).getPath();
  }

  private static String run(List<String> command) throws Exception {
    Process process = new ProcessBuilder(command).redirectErrorStream(true).start();
    try {
      String output = new String(process.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
      assertTrue(process.waitFor(60, TimeUnit.SECONDS));
      return output.trim();
    }
    finally {
      process.destroyForcibly();
    }
  }

  private static class StartedListener implements ErlangDebuggerEventListener {
    private final CountDownLatch myStarted;

    StartedListener(@NotNull CountDownLatch started) {
      myStarted = started;
    }

    @Override
    public void debuggerStarted() {
      myStarted.countDown();
    }

    @Override
    public void failedToInterpretModules(String nodeName, List<String> modules) {
    }

    @Override
    public void failedToDebugRemoteNode(String nodeName, String error) {
    }

    @Override
    public void unknownMessage(String messageText) {
    }

    @Override
    public void failedToReceiveMessage(String error) {
    }

    @Override
    public void failedToSetBreakpoint(String module, int line, String errorMessage) {
    }

    @Override
    public void breakpointIsSet(String module, int line) {
    }

    @Override
    public void breakpointReached(OtpErlangPid pid, List<ErlangProcessSnapshot> snapshots) {
    }

    @Override
    public void debuggerStopped() {
    }

    @Override
    public void handleEvaluationResponse(OtpErlangObject response) {
    }

    @Override
    public void evaluationFailed(String errorMessage) {
    }
  }
}
