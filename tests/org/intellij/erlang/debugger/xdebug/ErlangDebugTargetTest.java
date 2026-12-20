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

package org.intellij.erlang.debugger.xdebug;

import com.ericsson.otp.erlang.OtpErlangAtom;
import com.ericsson.otp.erlang.OtpErlangInt;
import com.ericsson.otp.erlang.OtpErlangList;
import com.ericsson.otp.erlang.OtpErlangObject;
import com.ericsson.otp.erlang.OtpErlangPid;
import com.ericsson.otp.erlang.OtpErlangString;
import com.ericsson.otp.erlang.OtpErlangTuple;
import com.ericsson.otp.erlang.OtpInputStream;
import com.intellij.execution.ExecutionException;
import com.intellij.execution.configurations.GeneralCommandLine;
import com.intellij.execution.executors.DefaultDebugExecutor;
import com.intellij.execution.process.NopProcessHandler;
import com.intellij.execution.runners.ExecutionEnvironment;
import com.intellij.execution.runners.ExecutionEnvironmentBuilder;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.application.WriteAction;
import com.intellij.openapi.progress.ProgressManager;
import com.intellij.openapi.projectRoots.ProjectJdkTable;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.roots.ModuleRootManager;
import com.intellij.openapi.roots.ModuleRootModificationUtil;
import com.intellij.openapi.util.SystemInfo;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.PlatformTestUtil;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import com.intellij.util.PathUtil;
import com.intellij.util.TimeoutUtil;
import com.intellij.util.containers.ContainerUtil;
import com.intellij.xdebugger.XDebugSession;
import com.intellij.xdebugger.XDebuggerUtil;
import com.intellij.xdebugger.XSourcePosition;
import com.intellij.xdebugger.breakpoints.XLineBreakpoint;
import org.intellij.erlang.application.ErlangApplicationConfiguration;
import org.intellij.erlang.application.ErlangApplicationRunConfigurationType;
import org.intellij.erlang.application.ErlangApplicationRunningState;
import org.intellij.erlang.debugger.node.ErlangDebuggerEventListener;
import org.intellij.erlang.debugger.node.ErlangDebuggerNode;
import org.intellij.erlang.debugger.node.ErlangProcessSnapshot;
import org.intellij.erlang.debugger.remote.ErlangRemoteDebugRunConfiguration;
import org.intellij.erlang.debugger.remote.ErlangRemoteDebugRunningState;
import org.intellij.erlang.eunit.ErlangEunitReporterModule;
import org.intellij.erlang.eunit.ErlangUnitRunConfiguration;
import org.intellij.erlang.eunit.ErlangUnitRunConfigurationType;
import org.intellij.erlang.eunit.ErlangUnitRunningState;
import org.intellij.erlang.jps.model.JpsErlangSdkType;
import org.intellij.erlang.runconfig.ErlangRunConfigurationBase;
import org.intellij.erlang.runconfig.ErlangRunningState;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;

import java.io.DataInputStream;
import java.io.File;
import java.lang.reflect.Proxy;
import java.net.Socket;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;

public class ErlangDebugTargetTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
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

  // #616: "-run debugnode main" blocks until the session ends, so the user's flags must come before it
  public void testErlFlagsPrecedeDebugNode() throws Exception {
    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
    configuration.setModuleAndFunction("riak_dt_runner boot");
    configuration.setErlFlags("-s lager start -extra foo bar");
    ExecutionEnvironment environment = createEnvironment(configuration);
    ErlangApplicationRunningState state = new ErlangApplicationRunningState(environment, getModule(), configuration);

    GeneralCommandLine commandLine = new GeneralCommandLine();
    ErlangXDebugProcess.addDebugTargetParameters(commandLine, state, prepare(environment, state).codePath(), 4242);

    assertEquals(List.of("-pa", "/src", "-s", "lager", "start", "-run", "debugnode", "main", "4242", "-noshell",
                         "-s", "init", "stop", "-extra", "foo", "bar"), commandLine.getParametersList().getList());
  }

  public void testPrepareFindsCodePathAndModulesToInterpret() throws Exception {
    VirtualFile debugged = myFixture.addFileToProject("debugged.erl", "-module(debugged).").getVirtualFile();
    myFixture.addFileToProject("skipped.erl", "-module(skipped).");
    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
    configuration.getDebugOptions().setModulesNotToInterpret(Set.of("skipped"));
    ExecutionEnvironment environment = createEnvironment(configuration);

    ErlangXDebugProcess.SetUp setUp = prepare(environment, new ErlangApplicationRunningState(environment, getModule(), configuration));

    assertEquals(List.of("-pa", "/src"), setUp.codePath());
    assertEquals(List.of(PathUtil.getLocalPath(debugged)), setUp.moduleSourcePaths());
    assertTrue(new File(setUp.beamsDirectory(), "debugnode.beam").isFile());
  }

  // a write action waits for a blocking read action, and the EDT with it, so the scan of the sources must give way
  public void testScanForModulesToInterpretGivesWayToWriteActions() throws Exception {
    myFixture.addFileToProject("debugged.erl", "-module(debugged).");
    CountDownLatch inScan = new CountDownLatch(1);
    AtomicBoolean written = new AtomicBoolean();
    AtomicBoolean waited = new AtomicBoolean();
    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance()) {
        @Override
        public ErlangDebugOptions getDebugOptions() {
          if (waited.compareAndSet(false, true)) {
            inScan.countDown();
            long end = System.currentTimeMillis() + 10_000;
            while (!written.get() && System.currentTimeMillis() < end) {
              ProgressManager.checkCanceled();
              TimeoutUtil.sleep(10);
            }
          }
          return super.getDebugOptions();
        }
      };
    ExecutionEnvironment environment = createEnvironment(configuration);
    ErlangApplicationRunningState state = new ErlangApplicationRunningState(environment, getModule(), configuration);
    Future<ErlangXDebugProcess.SetUp> setUp = ApplicationManager.getApplication().executeOnPooledThread(() -> ErlangXDebugProcess.prepare(environment, state));
    PlatformTestUtil.waitWithEventsDispatching("the scan did not start", () -> inScan.getCount() == 0, 30);

    long start = System.currentTimeMillis();
    WriteAction.run(() -> written.set(true));
    long writeWait = System.currentTimeMillis() - start;

    PlatformTestUtil.waitWithEventsDispatching("prepare did not finish", setUp::isDone, 30);
    assertNotEmpty(setUp.get().moduleSourcePaths());
    assertTrue("a write action waited " + writeWait + " ms for the scan of the sources", writeWait < 5_000);
  }

  // EUnit puts its reporter module on the code path in a directory of its own, made for one session
  public void testEunitReporterDirectoryIsDeletedWhenTargetTerminates() throws Exception {
    ErlangUnitRunConfiguration configuration =
      new ErlangUnitRunConfiguration(getProject(), "eunit", ErlangUnitRunConfigurationType.getInstance());
    ExecutionEnvironment environment = createEnvironment(configuration);
    ErlangXDebugProcess.SetUp setUp = prepare(environment, new ErlangUnitRunningState(environment, getModule(), configuration));
    File reporter = ContainerUtil.find(ContainerUtil.map(setUp.codePath(), File::new),
                                       file -> file.getName().startsWith(ErlangEunitReporterModule.MODULE_NAME));
    assertNotNull("no reporter directory on the code path " + setUp.codePath(), reporter);
    assertTrue(new File(reporter, ErlangEunitReporterModule.MODULE_NAME + ".beam").isFile());
    NopProcessHandler processHandler = new NopProcessHandler();
    ErlangXDebugProcess.deleteBeamsOnTermination(processHandler, setUp);
    processHandler.startNotify();

    processHandler.destroyProcess();

    PlatformTestUtil.waitWithEventsDispatching("the reporter directory of the session is left after the debug target terminated",
                                               () -> !reporter.exists() && !setUp.beamsDirectory().exists(), 30);
  }

  // a write action waits for a read action, and the EDT with it, so the reporter directory must be made outside one
  public void testEunitReporterDirectoryIsCreatedOutsideReadAction() throws Exception {
    ErlangUnitRunConfiguration configuration =
      new ErlangUnitRunConfiguration(getProject(), "eunit", ErlangUnitRunConfigurationType.getInstance());
    ExecutionEnvironment environment = createEnvironment(configuration);
    AtomicReference<Boolean> readAccess = new AtomicReference<>();
    ErlangUnitRunningState state = new ErlangUnitRunningState(environment, getModule(), configuration) {
      @Override
      public @NotNull List<File> createCodePathDirectories() throws ExecutionException {
        readAccess.set(ApplicationManager.getApplication().isReadAccessAllowed());
        return super.createCodePathDirectories();
      }
    };

    prepare(environment, state);

    assertEquals("the reporter directory is created under a read action", Boolean.FALSE, readAccess.get());
  }

  @NotNull
  private ExecutionEnvironment createEnvironment(@NotNull ErlangRunConfigurationBase<?> configuration) throws ExecutionException {
    configuration.getConfigurationModule().setModule(getModule());
    return ExecutionEnvironmentBuilder
      .create(getProject(), DefaultDebugExecutor.getDebugExecutorInstance(), configuration)
      .runner(new ErlangDebugRunner())
      .build();
  }

  // the runner calls prepare on a pooled thread; the EDT dispatches events meanwhile, as in the IDE
  @NotNull
  private static ErlangXDebugProcess.SetUp prepare(@NotNull ExecutionEnvironment environment,
                                                   @NotNull ErlangRunningState state) throws Exception {
    Future<ErlangXDebugProcess.SetUp> setUp =
      ApplicationManager.getApplication().executeOnPooledThread(() -> ErlangXDebugProcess.prepare(environment, state));
    PlatformTestUtil.waitWithEventsDispatching("prepare did not finish", setUp::isDone, 30);
    return setUp.get();
  }

  public void testStopUnblocksDebuggerNodeBeforeConnect() throws Exception {
    CountDownLatch stopped = new CountDownLatch(1);
    ErlangDebuggerNode node = new ErlangDebuggerNode(new StoppedListener(stopped));

    node.stop();

    assertTrue("the debugger node must stop without a connection", stopped.await(10, TimeUnit.SECONDS));
  }

  // a user flag that fails at boot kills the debug target before it connects
  public void testDebuggerNodeStopsWhenTargetTerminatesBeforeConnect() throws Exception {
    CountDownLatch stopped = new CountDownLatch(1);
    ErlangDebuggerNode node = new ErlangDebuggerNode(new StoppedListener(stopped));
    NopProcessHandler processHandler = new NopProcessHandler();
    ErlangXDebugProcess.stopDebuggerNodeOnTermination(processHandler, node);
    processHandler.startNotify();

    processHandler.destroyProcess();

    assertTrue("the debugger node must stop when the debug target terminates", stopped.await(10, TimeUnit.SECONDS));
  }

  public void testBeamsAreDeletedWhenTargetTerminates() throws Exception {
    File beams = FileUtil.createTempDirectory("intellij_erlang_debugger_", null);
    FileUtil.writeToFile(new File(beams, "debugnode.beam"), "");
    NopProcessHandler processHandler = new NopProcessHandler();
    ErlangXDebugProcess.deleteBeamsOnTermination(processHandler, new ErlangXDebugProcess.SetUp(beams, List.of(), List.of(), List.of()));
    processHandler.startNotify();

    processHandler.destroyProcess();

    PlatformTestUtil.waitWithEventsDispatching("the beams of the session must be deleted when the debug target terminates",
                                               () -> !beams.exists(), 30);
  }

  // #1324: the mock SDK has no bin/erl, so starting the debug target fails after the debugger node has opened its port;
  // the failed start must stop the node instead of leaving its server thread in accept() until the IDE exits
  public void testFailedStartStopsDebuggerNode() throws Exception {
    ErlangApplicationConfiguration configuration =
      new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
    configuration.getConfigurationModule().setModule(getModule());
    configuration.setModuleAndFunction("app main");
    ExecutionEnvironment environment = ExecutionEnvironmentBuilder
      .create(getProject(), DefaultDebugExecutor.getDebugExecutorInstance(), configuration)
      .build();
    ErlangApplicationRunningState state = new ErlangApplicationRunningState(environment, getModule(), configuration);
    Set<Thread> serversBefore = debuggerServerThreads();

    File beams = FileUtil.createTempDirectory("intellij_erlang_debugger_", null);
    ErlangXDebugProcess.SetUp setUp = new ErlangXDebugProcess.SetUp(beams, List.of(), List.of(), List.of());

    AtomicReference<ExecutionException> startError = new AtomicReference<>();
    Future<?> started = ApplicationManager.getApplication().executeOnPooledThread(() -> {
      try {
        ErlangXDebugProcess.startTarget(environment, state, setUp);
      }
      catch (ExecutionException e) {
        startError.set(e);
      }
    });
    PlatformTestUtil.waitWithEventsDispatching("startTarget did not finish", started::isDone, 30);
    started.get();
    assertNotNull("starting the debug target must fail without bin/erl in the SDK", startError.get());

    Set<Thread> leaked;
    long deadline = System.currentTimeMillis() + 10_000;
    do {
      leaked = debuggerServerThreads();
      leaked.removeAll(serversBefore);
      if (leaked.isEmpty()) break;
      Thread.sleep(100);
    }
    while (System.currentTimeMillis() < deadline);
    assertTrue("a failed debug start (" + startError.get().getMessage() + ") left " + leaked.size() + " debugger server thread(s) in accept(): " + leaked, leaked.isEmpty());
  }

  public void testDeferredEventListenerReplaysEarlyEventsAndDiscardsOnFailure() {
    List<String> events = new ArrayList<>();
    ErlangDebuggerEventListener recording = new StoppedListener(new CountDownLatch(1)) {
      @Override
      public void debuggerStarted() {
        events.add("started");
      }

      @Override
      public void failedToInterpretModules(String nodeName, List<String> modules) {
        events.add("interpretFailed:" + nodeName + ":" + modules);
      }

      @Override
      public void failedToDebugRemoteNode(String nodeName, String error) {
        events.add("remoteFailed:" + nodeName + ":" + error);
      }

      @Override
      public void unknownMessage(String messageText) {
        events.add("unknown:" + messageText);
      }

      @Override
      public void failedToReceiveMessage(String error) {
        events.add("receiveFailed:" + error);
      }

      @Override
      public void failedToSetBreakpoint(String module, int line, String errorMessage) {
        events.add("bpFailed:" + module + ":" + line + ":" + errorMessage);
      }

      @Override
      public void breakpointIsSet(String module, int line) {
        events.add("bpSet:" + module + ":" + line);
      }

      @Override
      public void breakpointReached(OtpErlangPid pid, List<ErlangProcessSnapshot> snapshots) {
        events.add("bpReached:" + pid + ":" + snapshots.size());
      }

      @Override
      public void handleEvaluationResponse(OtpErlangObject response) {
        events.add("evalOk:" + response);
      }

      @Override
      public void evaluationFailed(String errorMessage) {
        events.add("evalFailed:" + errorMessage);
      }

      @Override
      public void debuggerStopped() {
        events.add("stopped");
      }
    };

    OtpErlangPid pid = new OtpErlangPid("node@host", 1, 2, 3);
    ErlangXDebugProcess.DeferredEventListener listener = new ErlangXDebugProcess.DeferredEventListener();
    listener.debuggerStarted();
    listener.failedToInterpretModules("node@host", List.of("mod_a", "mod_b"));
    listener.failedToDebugRemoteNode("remote@host", "failed_to_connect");
    listener.unknownMessage("early");
    listener.failedToReceiveMessage("bad_packet");
    listener.failedToSetBreakpoint("app", 4, "no_debug_info");
    listener.breakpointIsSet("app", 5);
    listener.breakpointReached(pid, List.of());
    listener.handleEvaluationResponse(new OtpErlangAtom("ok"));
    listener.evaluationFailed("timeout");
    assertEmpty(events);

    listener.attach(recording);
    listener.debuggerStopped();
    assertEquals(List.of("started",
                         "interpretFailed:node@host:[mod_a, mod_b]",
                         "remoteFailed:remote@host:failed_to_connect",
                         "unknown:early",
                         "receiveFailed:bad_packet",
                         "bpFailed:app:4:no_debug_info",
                         "bpSet:app:5",
                         "bpReached:" + pid + ":0",
                         "evalOk:ok",
                         "evalFailed:timeout",
                         "stopped"),
                 events);

    events.clear();
    ErlangXDebugProcess.DeferredEventListener discarded = new ErlangXDebugProcess.DeferredEventListener();
    discarded.debuggerStarted();
    discarded.discard();
    discarded.debuggerStopped();
    discarded.attach(recording);
    discarded.debuggerStopped();
    assertEmpty(events);
  }

  public void testEarlyDebuggerStopIsDeferredUntilSessionInitialized() throws Exception {
    withStubErlSdk(() -> {
      ErlangApplicationConfiguration configuration =
        new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
      configuration.setModuleAndFunction("app main");
      configuration.setWorkDirectory(FileUtil.getTempDirectory());
      ExecutionEnvironment environment = createEnvironment(configuration);
      ErlangApplicationRunningState state = new ErlangApplicationRunningState(environment, getModule(), configuration);

      Set<Thread> serversBefore = debuggerServerThreads();
      ErlangXDebugProcess.SetUp setUp = prepare(environment, state);
      ErlangXDebugProcess.StartedTarget target = startTarget(environment, state, setUp);
      try {
        try (Socket client = new Socket("127.0.0.1", target.debuggerNode().getLocalDebuggerPort())) {
          assertTrue(client.isConnected());
        }
        PlatformTestUtil.waitWithEventsDispatching("debugger node did not stop after early disconnect", () -> {
          Set<Thread> active = debuggerServerThreads();
          active.removeAll(serversBefore);
          return active.isEmpty();
        }, 30);

        AtomicBoolean sessionOwnsProcess = new AtomicBoolean(false);
        AtomicBoolean stopCalledBeforeOwned = new AtomicBoolean(false);
        AtomicBoolean stopCalledAfterOwned = new AtomicBoolean(false);
        XDebugSession session = createSessionProxy(environment, () -> {
          if (sessionOwnsProcess.get()) {
            stopCalledAfterOwned.set(true);
          }
          else {
            stopCalledBeforeOwned.set(true);
          }
        });

        ErlangXDebugProcess process = new ErlangXDebugProcess(session, environment, target);
        assertFalse("debuggerStopped() must not call session.stop() before the session owns the process",
                    stopCalledBeforeOwned.get());

        sessionOwnsProcess.set(true);
        process.sessionInitialized();
        assertTrue("buffered debuggerStopped() must stop the session once initialized", stopCalledAfterOwned.get());
        process.stop();
      }
      finally {
        abortOnPooledThread(target);
      }
    });
  }

  public void testLocalSessionSendsInterpretBreakpointThenRunDebugger() throws Exception {
    VirtualFile appFile = myFixture.addFileToProject("app.erl", "-module(app).\nmain(_A, _B) -> ok.\n").getVirtualFile();
    withStubErlSdk(() -> {
      ErlangApplicationConfiguration configuration =
        new ErlangApplicationConfiguration(getProject(), "app", ErlangApplicationRunConfigurationType.getInstance());
      configuration.setModuleAndFunction("app main");
      configuration.setParams("1 2");
      configuration.setWorkDirectory(FileUtil.getTempDirectory());
      ExecutionEnvironment environment = createEnvironment(configuration);
      ErlangApplicationRunningState state = new ErlangApplicationRunningState(environment, getModule(), configuration);

      ErlangXDebugProcess.SetUp setUp = prepare(environment, state);
      ErlangXDebugProcess.StartedTarget target = startTarget(environment, state, setUp);
      try (Socket client = new Socket("127.0.0.1", target.debuggerNode().getLocalDebuggerPort())) {
        client.setSoTimeout(5_000);
        DataInputStream in = new DataInputStream(client.getInputStream());

        OtpErlangTuple first = readCommand(in);
        assertEquals(new OtpErlangAtom("interpret_modules"), first.elementAt(0));
        OtpErlangList modules = (OtpErlangList) first.elementAt(1);
        assertEquals(1, modules.arity());
        assertEquals(new OtpErlangString(PathUtil.getLocalPath(appFile)), modules.elementAt(0));

        XDebugSession session = createSessionProxy(environment, () -> {});
        ErlangXDebugProcess process = new ErlangXDebugProcess(session, environment, target);
        XSourcePosition position = XDebuggerUtil.getInstance().createPosition(appFile, 1);
        assertNotNull(position);
        process.addBreakpoint(createLineBreakpointProxy(position));
        process.sessionInitialized();

        OtpErlangTuple second = readCommand(in);
        assertEquals(new OtpErlangAtom("set_breakpoint"), second.elementAt(0));
        assertEquals(new OtpErlangAtom("app"), second.elementAt(1));
        assertEquals(new OtpErlangInt(2), second.elementAt(2));

        OtpErlangTuple third = readCommand(in);
        assertEquals(new OtpErlangAtom("run_debugger"), third.elementAt(0));
        assertEquals(new OtpErlangAtom("app"), third.elementAt(1));
        assertEquals(new OtpErlangAtom("main"), third.elementAt(2));
        assertEquals(new OtpErlangString("[1,2]"), third.elementAt(3));

        process.stop();
      }
      finally {
        abortOnPooledThread(target);
      }
    });
  }

  public void testRemoteSessionSendsInterpretThenDebugRemoteNode() throws Exception {
    VirtualFile appFile = myFixture.addFileToProject("remote_app.erl", "-module(remote_app).\n").getVirtualFile();

    ErlangRemoteDebugRunConfiguration invalidConfig = new ErlangRemoteDebugRunConfiguration(getProject(), "remote-invalid");
    ExecutionEnvironment invalidEnv = createEnvironment(invalidConfig);
    ErlangRemoteDebugRunningState invalidState = new ErlangRemoteDebugRunningState(invalidEnv, getModule(), invalidConfig);
    File dummyBeams = FileUtil.createTempDirectory("intellij_erlang_debugger_", null);
    try {
      AtomicReference<ExecutionException> missingNodeError = new AtomicReference<>();
      Future<?> failed = ApplicationManager.getApplication().executeOnPooledThread(() -> {
        try {
          ErlangXDebugProcess.startTarget(invalidEnv, invalidState,
                                          new ErlangXDebugProcess.SetUp(dummyBeams, List.of(), List.of(), List.of()));
        }
        catch (ExecutionException e) {
          missingNodeError.set(e);
        }
      });
      PlatformTestUtil.waitWithEventsDispatching("startTarget did not finish", failed::isDone, 30);
      failed.get();
      assertNotNull("missing remote node name must fail startTarget", missingNodeError.get());
      assertTrue(missingNodeError.get().getMessage().contains("remote Erlang node is not specified"));
    }
    finally {
      FileUtil.delete(dummyBeams);
    }

    withStubErlSdk(() -> {
      ErlangRemoteDebugRunConfiguration configuration = new ErlangRemoteDebugRunConfiguration(getProject(), "remote");
      configuration.setRemoteErlangNodeName("remote@host");
      configuration.setCookie("secret");
      ExecutionEnvironment environment = createEnvironment(configuration);
      ErlangRemoteDebugRunningState state = new ErlangRemoteDebugRunningState(environment, getModule(), configuration) {
        @Override
        public String getWorkDirectory() {
          return FileUtil.getTempDirectory();
        }
      };

      ErlangXDebugProcess.SetUp setUp = prepare(environment, state);
      ErlangXDebugProcess.StartedTarget target = startTarget(environment, state, setUp);
      try (Socket client = new Socket("127.0.0.1", target.debuggerNode().getLocalDebuggerPort())) {
        client.setSoTimeout(5_000);
        DataInputStream in = new DataInputStream(client.getInputStream());

        OtpErlangTuple first = readCommand(in);
        assertEquals(new OtpErlangAtom("interpret_modules"), first.elementAt(0));
        OtpErlangList modules = (OtpErlangList) first.elementAt(1);
        assertEquals(1, modules.arity());
        assertEquals(new OtpErlangString(PathUtil.getLocalPath(appFile)), modules.elementAt(0));

        OtpErlangTuple second = readCommand(in);
        assertEquals(new OtpErlangAtom("debug_remote_node"), second.elementAt(0));
        assertEquals(new OtpErlangAtom("remote@host"), second.elementAt(1));
        assertEquals(new OtpErlangAtom("secret"), second.elementAt(2));

        XDebugSession session = createSessionProxy(environment, () -> {});
        ErlangXDebugProcess process = new ErlangXDebugProcess(session, environment, target);
        process.sessionInitialized();
        process.stop();
      }
      finally {
        abortOnPooledThread(target);
      }
    });
  }

  @NotNull
  private static ErlangXDebugProcess.StartedTarget startTarget(@NotNull ExecutionEnvironment environment,
                                                               @NotNull ErlangRunningState state,
                                                               @NotNull ErlangXDebugProcess.SetUp setUp) throws Exception {
    Future<ErlangXDebugProcess.StartedTarget> started =
      ApplicationManager.getApplication().executeOnPooledThread(() -> ErlangXDebugProcess.startTarget(environment, state, setUp));
    PlatformTestUtil.waitWithEventsDispatching("startTarget did not finish", started::isDone, 30);
    return started.get();
  }

  private static void abortOnPooledThread(@NotNull ErlangXDebugProcess.StartedTarget target) throws Exception {
    Future<?> aborted = ApplicationManager.getApplication().executeOnPooledThread(target::abort);
    PlatformTestUtil.waitWithEventsDispatching("abort did not finish", aborted::isDone, 30);
    aborted.get();
  }

  @NotNull
  private static OtpErlangTuple readCommand(@NotNull DataInputStream in) throws Exception {
    int size = in.readInt();
    byte[] payload = new byte[size];
    in.readFully(payload);
    OtpInputStream otpIn = new OtpInputStream(payload);
    return (OtpErlangTuple) otpIn.read_any();
  }

  @NotNull
  private XDebugSession createSessionProxy(@NotNull ExecutionEnvironment environment, @NotNull Runnable onStop) {
    return (XDebugSession) Proxy.newProxyInstance(
      ErlangDebugTargetTest.class.getClassLoader(), new Class<?>[]{XDebugSession.class},
      (proxy, method, args) -> {
        if (method.getName().equals("getRunProfile")) return environment.getRunProfile();
        if (method.getName().equals("getProject")) return getProject();
        if (method.getName().equals("stop")) {
          onStop.run();
          return null;
        }
        if (method.getName().equals("toString")) return "session";
        if (method.getName().equals("hashCode")) return System.identityHashCode(proxy);
        if (method.getName().equals("equals")) return proxy == args[0];
        Class<?> type = method.getReturnType();
        if (type == boolean.class) return false;
        if (type == int.class) return 0;
        if (type == long.class) return 0L;
        return null;
      });
  }

  @SuppressWarnings("unchecked")
  @NotNull
  private static XLineBreakpoint<ErlangLineBreakpointProperties> createLineBreakpointProxy(@NotNull XSourcePosition position) {
    return (XLineBreakpoint<ErlangLineBreakpointProperties>) Proxy.newProxyInstance(
      ErlangDebugTargetTest.class.getClassLoader(), new Class<?>[]{XLineBreakpoint.class},
      (proxy, method, args) -> {
        if (method.getName().equals("getSourcePosition")) return position;
        if (method.getName().equals("toString")) return "breakpoint";
        if (method.getName().equals("hashCode")) return System.identityHashCode(proxy);
        if (method.getName().equals("equals")) return proxy == args[0];
        Class<?> type = method.getReturnType();
        if (type == boolean.class) return false;
        if (type == int.class) return 0;
        if (type == long.class) return 0L;
        return null;
      });
  }

  private void withStubErlSdk(@NotNull ThrowingAction action) throws Exception {
    File sdkHome = FileUtil.createTempDirectory("mock_erl_sdk_", null);
    assertTrue(new File(sdkHome, "lib").mkdirs());
    File erl = JpsErlangSdkType.getByteCodeInterpreterExecutable(sdkHome.getPath());
    assertTrue(erl.getParentFile().mkdirs());
    if (SystemInfo.isWindows) {
      FileUtil.copy(new File(System.getProperty("java.home"), "bin/java.exe"), erl);
    }
    else {
      FileUtil.writeToFile(erl, "#!/bin/sh\nsleep 60\n");
      assertTrue(erl.setExecutable(true));
    }
    Sdk previousSdk = ModuleRootManager.getInstance(getModule()).getSdk();
    Sdk stubSdk = ErlangSdkType.createMockSdk(sdkHome.getPath(), ErlangSdkRelease.V_25_0);
    WriteAction.run(() -> ProjectJdkTable.getInstance().addJdk(stubSdk));
    ModuleRootModificationUtil.setModuleSdk(getModule(), stubSdk);
    try {
      action.run();
    }
    finally {
      ModuleRootModificationUtil.setModuleSdk(getModule(), previousSdk);
      WriteAction.run(() -> ProjectJdkTable.getInstance().removeJdk(stubSdk));
      FileUtil.delete(sdkHome);
    }
  }

  @FunctionalInterface
  private interface ThrowingAction {
    void run() throws Exception;
  }

  private static Set<Thread> debuggerServerThreads() {
    Set<Thread> threads = new HashSet<>();
    for (Map.Entry<Thread, StackTraceElement[]> entry : Thread.getAllStackTraces().entrySet()) {
      for (StackTraceElement element : entry.getValue()) {
        if (element.getClassName().equals(ErlangDebuggerNode.class.getName()) &&
            element.getMethodName().equals("runDebuggerServerImpl")) {
          threads.add(entry.getKey());
          break;
        }
      }
    }
    return threads;
  }

  private static class StoppedListener implements ErlangDebuggerEventListener {
    private final CountDownLatch myStopped;

    StoppedListener(CountDownLatch stopped) {
      myStopped = stopped;
    }

    @Override
    public void debuggerStopped() {
      myStopped.countDown();
    }

    @Override
    public void debuggerStarted() {
    }

    @Override
    public void failedToReceiveMessage(String error) {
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
    public void failedToSetBreakpoint(String module, int line, String errorMessage) {
    }

    @Override
    public void breakpointIsSet(String module, int line) {
    }

    @Override
    public void breakpointReached(OtpErlangPid pid, List<ErlangProcessSnapshot> snapshots) {
    }

    @Override
    public void handleEvaluationResponse(OtpErlangObject response) {
    }

    @Override
    public void evaluationFailed(String errorMessage) {
    }
  }
}
