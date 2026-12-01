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
import com.ericsson.otp.erlang.OtpExternal;
import com.ericsson.otp.erlang.OtpInputStream;
import com.ericsson.otp.erlang.OtpOutputStream;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.testFramework.fixtures.BasePlatformTestCase;
import org.intellij.erlang.debugger.node.commands.ErlangDebuggerCommandsProducer;
import org.intellij.erlang.jps.model.JpsErlangSdkType;

import java.io.DataInputStream;
import java.io.File;
import java.io.IOException;
import java.io.OutputStream;
import java.net.ServerSocket;
import java.net.Socket;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.TimeUnit;

/**
 * Starts the debugger beams on a real Erlang node, talks to them over a plain socket in place of the IDE's debugger
 * node, and measures the message the debugger sends when a process stops at a breakpoint. Needs the Erlang SDK from
 * the erlang.sdk.path system property, so it runs in testCompilation.
 */
public class ErlangDebugSnapshotSizeTest extends BasePlatformTestCase {
  private static final String MODULE = "snapshot_size_target";
  // The 0-based line of "sum([]) -> 0;", as ErlangXDebugProcess passes it.
  private static final int BASE_CLAUSE_LINE = 4;

  private final List<Process> myProcesses = new ArrayList<>();
  private File myTempDir;
  private String mySdkPath;

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    mySdkPath = JpsErlangSdkType.getTestsSdkPath();
    myTempDir = FileUtil.createTempDirectory("debug_snapshot_size", null);
  }

  @Override
  protected void tearDown() throws Exception {
    try {
      for (Process process : myProcesses) {
        process.destroyForcibly();
      }
    }
    finally {
      super.tearDown();
    }
  }

  // Every frame of sum/1 holds the rest of the list, so a stop that sends the bindings and arguments of every frame
  // grows with the square of the recursion depth.
  public void testSnapshotDoesNotGrowQuadraticallyWithRecursionDepth() throws Exception {
    File source = compileModule();
    int size1000 = breakpointReachedSize(source, 1000);
    int size2000 = breakpointReachedSize(source, 2000);
    assertTrue("the breakpoint_reached message for go(2000) is " + size2000 + " bytes, for go(1000) " + size1000 +
               " bytes: doubling the recursion depth must not quadruple it", size2000 < 3L * size1000);
  }

  private int breakpointReachedSize(File source, int n) throws Exception {
    try (ServerSocket serverSocket = new ServerSocket(0)) {
      serverSocket.setSoTimeout((int)TimeUnit.SECONDS.toMillis(60));
      start(Arrays.asList(erl(), "-pa", new File("resources/debugger/beams/" + beams()).getAbsolutePath(),
                          "-run", "debugnode", "main", String.valueOf(serverSocket.getLocalPort()),
                          "-sname", "debugger_node_" + System.nanoTime(), "-noshell"));
      try (Socket socket = serverSocket.accept()) {
        socket.setSoTimeout((int)TimeUnit.SECONDS.toMillis(120));
        send(socket, ErlangDebuggerCommandsProducer.getInterpretModulesCommand(List.of(source.getPath())).toMessage());
        send(socket, ErlangDebuggerCommandsProducer.getSetBreakpointCommand(MODULE, BASE_CLAUSE_LINE).toMessage());
        send(socket, ErlangDebuggerCommandsProducer.getRunDebuggerCommand(MODULE, "go", List.of(String.valueOf(n))).toMessage());
        DataInputStream in = new DataInputStream(socket.getInputStream());
        while (true) {
          int size = in.readInt();
          byte[] bytes = new byte[size];
          in.readFully(bytes);
          if ("breakpoint_reached".equals(messageName(bytes))) {
            return size;
          }
        }
      }
    }
  }

  // Reads only the tag of a message, so that the large message is not decoded.
  private static String messageName(byte[] bytes) throws Exception {
    OtpInputStream in = new OtpInputStream(bytes);
    in.read1(); // the version tag
    in.read_tuple_head();
    return in.read_atom();
  }

  private static void send(Socket socket, OtpErlangObject message) throws IOException {
    OutputStream out = socket.getOutputStream();
    byte[] bytes = new OtpOutputStream(message).toByteArray();
    out.write(ByteBuffer.allocate(4).putInt(1 + bytes.length).array());
    out.write(OtpExternal.versionTag);
    out.write(bytes);
    out.flush();
  }

  private File compileModule() throws Exception {
    File source = new File(myTempDir, MODULE + ".erl");
    FileUtil.copy(new File("testData/debugger/snapshotSize/" + MODULE + ".erl"), source);
    String erlc = JpsErlangSdkType.getByteCodeCompilerExecutable(mySdkPath).getPath();
    assertEquals("", run(Arrays.asList(erlc, "+debug_info", "-o", myTempDir.getPath(), source.getPath())));
    return source;
  }

  private String beams() throws Exception {
    String release = run(Arrays.asList(erl(), "-noshell", "-eval", "io:put_chars(erlang:system_info(otp_release)), halt()."));
    return Integer.parseInt(release) >= 27 ? "otp_27_plus" : "otp_pre_27";
  }

  private String erl() {
    return JpsErlangSdkType.getByteCodeInterpreterExecutable(mySdkPath).getPath();
  }

  private Process start(List<String> command) throws IOException {
    Process process = new ProcessBuilder(command).redirectErrorStream(true).redirectOutput(ProcessBuilder.Redirect.DISCARD).start();
    myProcesses.add(process);
    return process;
  }

  private String run(List<String> command) throws Exception {
    Process process = new ProcessBuilder(command).redirectErrorStream(true).start();
    myProcesses.add(process);
    String output = new String(process.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    assertTrue(process.waitFor(60, TimeUnit.SECONDS));
    return output.trim();
  }
}
