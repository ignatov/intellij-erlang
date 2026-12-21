/*
 * Copyright 2012-2015 Sergey Ignatov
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

import com.ericsson.otp.erlang.OtpErlangObject;
import com.ericsson.otp.erlang.OtpErlangPid;
import com.intellij.execution.ExecutionException;
import com.intellij.execution.configurations.GeneralCommandLine;
import com.intellij.execution.process.OSProcessHandler;
import com.intellij.execution.process.ProcessEvent;
import com.intellij.execution.process.ProcessHandler;
import com.intellij.execution.process.ProcessListener;
import com.intellij.execution.runners.ExecutionEnvironment;
import com.intellij.execution.ui.ConsoleView;
import com.intellij.execution.ui.ExecutionConsole;
import com.intellij.icons.AllIcons;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.application.ReadAction;
import com.intellij.openapi.editor.Document;
import com.intellij.openapi.fileEditor.FileDocumentManager;
import com.intellij.openapi.fileTypes.FileType;
import com.intellij.openapi.module.Module;
import com.intellij.openapi.progress.ProgressManager;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.ui.MessageType;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.testFramework.LightVirtualFile;
import com.intellij.util.PathUtil;
import com.intellij.util.ResourceUtil;
import com.intellij.util.concurrency.ThreadingAssertions;
import com.intellij.util.containers.ContainerUtil;
import com.intellij.xdebugger.XDebugProcess;
import com.intellij.xdebugger.XDebugSession;
import com.intellij.xdebugger.XExpression;
import com.intellij.xdebugger.XSourcePosition;
import com.intellij.xdebugger.breakpoints.XBreakpointHandler;
import com.intellij.xdebugger.breakpoints.XLineBreakpoint;
import com.intellij.xdebugger.evaluation.EvaluationMode;
import com.intellij.xdebugger.evaluation.XDebuggerEditorsProvider;
import com.intellij.xdebugger.evaluation.XDebuggerEvaluator;
import com.intellij.xdebugger.frame.XSuspendContext;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.debugger.node.*;
import org.intellij.erlang.debugger.remote.ErlangRemoteDebugRunConfiguration;
import org.intellij.erlang.debugger.remote.ErlangRemoteDebugRunningState;
import org.intellij.erlang.debugger.xdebug.xvalue.ErlangXValueFactory;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.runconfig.ErlangRunConfigurationBase;
import org.intellij.erlang.runconfig.ErlangRunningState;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.statistics.ErlangUsageCounters;
import org.intellij.erlang.statistics.ErlangUsageKey;
import org.intellij.erlang.utils.ErlangModulesUtil;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;
import org.jetbrains.annotations.TestOnly;

import java.io.*;
import java.util.*;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.Consumer;

import static org.intellij.erlang.debugger.ErlangDebuggerLog.LOG;

public class ErlangXDebugProcess extends XDebugProcess implements ErlangDebuggerEventListener {
  private final XDebugSession mySession;
  private final ExecutionEnvironment myExecutionEnvironment;
  private final ErlangRunningState myRunningState;
  private final ErlangDebuggerNode myDebuggerNode;
  private final OSProcessHandler myErlangProcessHandler;
  @Nullable
  private final DeferredEventListener myEventListener;
  @Nullable
  private final Runnable myStartTargetCommand;
  private final ErlangDebugLocationResolver myLocationResolver;

  private final XBreakpointHandler<?>[] myBreakpointHandlers = new XBreakpointHandler[]{new ErlangLineBreakpointHandler(this)};
  private final ConcurrentHashMap<ErlangSourcePosition, XLineBreakpoint<ErlangLineBreakpointProperties>> myPositionToLineBreakpointMap =
    new ConcurrentHashMap<>();
  // The target of Run to Cursor, cleared at the next suspend. Without a user breakpoint on its line it has a temporary
  // breakpoint, removed then unless a user breakpoint is on its line by that time.
  // The interpreter has one breakpoint per line, which a user breakpoint added there meanwhile shares.
  private final Object myRunToPositionLock = new Object();
  private ErlangSourcePosition myRunToPosition; // guarded by myRunToPositionLock
  // The answers carry no request id, and the meta process of the debugged pid loses an answer when a second
  // evaluation reaches it during the first one, so only the head of the queue is sent to the node.
  private final Deque<PendingEvaluation> myEvaluations = new ArrayDeque<>();

  ErlangXDebugProcess(@NotNull XDebugSession session,
                      @NotNull ExecutionEnvironment env,
                      @NotNull StartedTarget target) {
    //TODO add debug build targets and make sure the project is built using them.
    super(session);
    mySession = session;

    session.setPauseActionSupported(false);

    myExecutionEnvironment = env;
    myRunningState = target.runningState();
    myDebuggerNode = target.debuggerNode();
    myErlangProcessHandler = target.processHandler();
    myEventListener = target.eventListener();
    myStartTargetCommand = target.startCommand();

    ErlangRunConfigurationBase<?> runConfig = getRunConfiguration();
    myLocationResolver = new ErlangDebugLocationResolver(runConfig.getProject(),
                                                         runConfig.getConfigurationModule().getModule(),
                                                         runConfig.isUseTestCodePath());
  }

  @TestOnly
  ErlangXDebugProcess(@NotNull XDebugSession session,
                      @NotNull ErlangDebuggerNode debuggerNode,
                      @NotNull ErlangDebugLocationResolver locationResolver) {
    super(session);
    mySession = session;
    myExecutionEnvironment = null;
    myRunningState = null;
    myDebuggerNode = debuggerNode;
    myErlangProcessHandler = null;
    myEventListener = null;
    myStartTargetCommand = null;
    myLocationResolver = locationResolver;
  }

  @NotNull
  public ErlangDebugLocationResolver getLocationResolver() {
    return myLocationResolver;
  }

  public synchronized void evaluateExpression(@NotNull String expression,
                                              @NotNull XDebuggerEvaluator.XEvaluationCallback callback,
                                              @NotNull ErlangTraceElement traceElement) {
    // need to pause the debugging session otherwise the callback might get invalidated
    mySession.pause();
    PendingEvaluation evaluation = new PendingEvaluation(myDebuggerNode.getLastSuspendedPid(), expression, callback, traceElement);
    myEvaluations.addLast(evaluation);
    if (myEvaluations.size() == 1) {
      send(evaluation);
    }
  }

  @Override
  public synchronized void handleEvaluationResponse(OtpErlangObject response) {
    PendingEvaluation evaluation = myEvaluations.pollFirst();
    if (evaluation != null) {
      PendingEvaluation next = myEvaluations.peekFirst();
      if (next != null) {
        send(next);
      }
      // the evaluation is already off the queue: an overflow must fail it here, not take the next one
      try {
        evaluation.callback().evaluated(ErlangXValueFactory.create(response));
      }
      catch (StackOverflowError e) {
        evaluation.callback().errorOccurred("The result is nested too deeply to show");
      }
      // resuming before the queued evaluations are answered would let them reach a running process
      if (next == null) {
        mySession.resume();
      }
    }
  }

  // An evaluation for a process that is no longer at a breakpoint gets no answer, so it must not keep the queue.
  // A process that is evaluating an expression at its breakpoint is reported as running, or as waiting in a receive
  // of interpreted code; its answer is on the way.
  @NotNull
  private synchronized List<PendingEvaluation> dropEvaluationsOfProcessesNotAtBreak(@NotNull List<ErlangProcessSnapshot> snapshots) {
    PendingEvaluation sent = myEvaluations.peekFirst();
    List<PendingEvaluation> dropped = new ArrayList<>();
    for (Iterator<PendingEvaluation> iterator = myEvaluations.iterator(); iterator.hasNext(); ) {
      PendingEvaluation evaluation = iterator.next();
      boolean atBreak = ContainerUtil.exists(snapshots, snapshot -> snapshot.getPid().equals(evaluation.pid()) &&
                                                                   ("break".equals(snapshot.getStatus()) ||
                                                                    "running".equals(snapshot.getStatus()) ||
                                                                    "waiting".equals(snapshot.getStatus())));
      if (!atBreak) {
        iterator.remove();
        dropped.add(evaluation);
      }
    }
    PendingEvaluation head = myEvaluations.peekFirst();
    if (head != null && head != sent) {
      send(head);
    }
    return dropped;
  }

  // An evaluation that is queued but not sent would reach the process after it has been resumed or stepped, and kill it.
  private void failUnsentEvaluationsOfLastSuspendedProcess() {
    List<PendingEvaluation> dropped = new ArrayList<>();
    synchronized (this) {
      OtpErlangPid pid = myDebuggerNode.getLastSuspendedPid();
      PendingEvaluation sent = myEvaluations.peekFirst();
      for (Iterator<PendingEvaluation> iterator = myEvaluations.iterator(); iterator.hasNext(); ) {
        PendingEvaluation evaluation = iterator.next();
        if (evaluation != sent && evaluation.pid().equals(pid)) {
          iterator.remove();
          dropped.add(evaluation);
        }
      }
    }
    for (PendingEvaluation evaluation : dropped) {
      evaluation.callback().errorOccurred("The process has been resumed");
    }
  }

  private void send(@NotNull PendingEvaluation evaluation) {
    myDebuggerNode.evaluate(evaluation.pid(), evaluation.expression(), evaluation.traceElement());
  }

  private record PendingEvaluation(@NotNull OtpErlangPid pid,
                                   @NotNull String expression,
                                   @NotNull XDebuggerEvaluator.XEvaluationCallback callback,
                                   @NotNull ErlangTraceElement traceElement) {
  }

  @Override
  public synchronized void evaluationFailed(String errorMessage) {
    PendingEvaluation evaluation = myEvaluations.pollFirst();
    if (evaluation != null) {
      PendingEvaluation next = myEvaluations.peekFirst();
      if (next != null) {
        send(next);
      }
      evaluation.callback().errorOccurred(errorMessage);
      if (next == null) {
        mySession.resume();
      }
    }
  }

  @Override
  public void debuggerStarted() {
    getSession().reportMessage("Debug process started", MessageType.INFO);
  }

  @Override
  public void failedToInterpretModules(String nodeName, List<String> modules) {
    String messagePrefix = "Failed to interpret modules on node " + nodeName + ": ";
    String modulesString = StringUtil.join(modules, ", ");
    String messageSuffix = ".\nMake sure they are compiled with debug_info option, their sources are located in same directory as .beam files, modules are available on the node.";
    String message = messagePrefix + modulesString + messageSuffix;
    getSession().reportMessage(message, MessageType.WARNING);
  }

  @Override
  public void failedToDebugRemoteNode(String nodeName, String error) {
    String message = "Failed to debug remote node '" + nodeName + "'. Details: " + error;
    getSession().reportMessage(message, MessageType.ERROR);
  }

  @Override
  public void unknownMessage(String messageText) {
    getSession().reportMessage("Unknown message received: " + messageText, MessageType.WARNING);
  }

  @Override
  public void failedToReceiveMessage(String error) {
    getSession().reportMessage("Failed to receive a message from the debugger. Details: " + error, MessageType.ERROR);
  }

  @Override
  public void failedToSetBreakpoint(String module, int line, String errorMessage) {
    boolean runToPositionFailed;
    synchronized (myRunToPositionLock) {
      runToPositionFailed = myRunToPosition != null && myRunToPosition.getErlangModuleName().equals(module) &&
                            myRunToPosition.getLine() == line;
      if (runToPositionFailed) {
        myRunToPosition = null;
      }
    }
    if (runToPositionFailed) {
      // the process has been resumed already, so it runs on as after Resume Program
      getSession().reportMessage("Run to Cursor cannot stop at line " + (line + 1) + " of " + module + ": " + errorMessage,
                                 MessageType.WARNING);
    }
    ErlangSourcePosition sourcePosition = ErlangSourcePosition.create(myLocationResolver, module, line);
    XLineBreakpoint<ErlangLineBreakpointProperties> breakpoint = getLineBreakpoint(sourcePosition);
    if (breakpoint != null) {
      getSession().updateBreakpointPresentation(breakpoint, AllIcons.Debugger.Db_invalid_breakpoint, errorMessage);
    }
  }

  @Override
  public void breakpointIsSet(String module, int line) {
  }

  @Override
  public void breakpointReached(final OtpErlangPid pid, List<ErlangProcessSnapshot> snapshots) {
    for (PendingEvaluation evaluation : dropEvaluationsOfProcessesNotAtBreak(snapshots)) {
      evaluation.callback().errorOccurred("The process is no longer at a breakpoint");
    }
    ErlangProcessSnapshot processInBreakpoint = ContainerUtil.find(snapshots, erlangProcessSnapshot -> erlangProcessSnapshot.getPid().equals(pid));
    assert processInBreakpoint != null;
    ErlangSourcePosition breakPosition = ErlangSourcePosition.create(myLocationResolver, processInBreakpoint);
    XLineBreakpoint<ErlangLineBreakpointProperties> breakpoint = getLineBreakpoint(breakPosition);
    ErlangSuspendContext suspendContext = new ErlangSuspendContext(this, pid, snapshots);
    if (breakpoint == null) {
      removeRunToPositionBreakpoint();
      getSession().positionReached(suspendContext);
    }
    else {
      boolean shouldSuspend = getSession().breakpointReached(breakpoint, null, suspendContext);
      if (shouldSuspend) {
        removeRunToPositionBreakpoint();
      }
      else if (isRunToPosition(breakPosition)) {
        // a user breakpoint that does not suspend must not let Run to Cursor run past its target
        removeRunToPositionBreakpoint();
        getSession().positionReached(suspendContext);
      }
      else {
        resume(suspendContext);
      }
    }
  }

  @Override
  public void debuggerStopped() {
    getSession().reportMessage("Debug process stopped", MessageType.INFO);
    getSession().stop();
  }

  @Nullable
  private XLineBreakpoint<ErlangLineBreakpointProperties> getLineBreakpoint(@Nullable ErlangSourcePosition sourcePosition) {
    return sourcePosition != null ? myPositionToLineBreakpointMap.get(sourcePosition) : null;
  }

  // the file I/O and the scan of the sources of a session, which ErlangDebugRunner does before the platform creates
  // the debug process on the EDT
  @NotNull
  static SetUp prepare(@NotNull ExecutionEnvironment environment, @NotNull ErlangRunningState runningState) throws ExecutionException {
    ThreadingAssertions.assertBackgroundThread();
    ErlangRunConfigurationBase<?> runConfiguration = (ErlangRunConfigurationBase<?>) environment.getRunProfile();
    // a write action cancels a non-blocking read action, which then starts again, instead of waiting for it
    List<String> moduleSourcePaths =
      ReadAction.nonBlocking(() -> getModulesToInterpret(environment.getProject(), runConfiguration)).executeSynchronously();
    List<String> modulesCodePath = ReadAction.computeBlocking(runningState::getModulesCodePath);
    String beamSubdir = ReadAction.computeBlocking(() -> resolveBeamDirectory(runningState.getModule()));
    File beamsDirectory = setUpErlangDebuggerCodePath(beamSubdir);
    List<File> codePathDirectories;
    try {
      codePathDirectories = runningState.createCodePathDirectories();
    }
    catch (ExecutionException | RuntimeException e) {
      FileUtil.delete(beamsDirectory);
      throw e;
    }
    List<String> codePath = new ArrayList<>();
    for (File directory : codePathDirectories) {
      codePath.add("-pa");
      codePath.add(PathUtil.toSystemIndependentName(directory.getPath()));
    }
    codePath.addAll(modulesCodePath);
    return new SetUp(beamsDirectory, codePathDirectories, codePath, moduleSourcePaths);
  }

  // what prepare() made for one session; the session owns the directories once it is started
  record SetUp(@NotNull File beamsDirectory,
               @NotNull List<File> codePathDirectories,
               @NotNull List<String> codePath,
               @NotNull List<String> moduleSourcePaths) {
    void deleteDirectories() {
      ThreadingAssertions.assertBackgroundThread();
      FileUtil.delete(beamsDirectory);
      codePathDirectories.forEach(FileUtil::delete);
    }
  }

  @NotNull
  private static List<String> getModulesToInterpret(@NotNull Project project, @NotNull ErlangRunConfigurationBase<?> runConfiguration) {
    Collection<ErlangFile> erlangModules = ErlangModulesUtil.getErlangModules(project);
    if (runConfiguration.isUseTestCodePath()) {
      HashSet<ErlangFile> erlangTestModules = new HashSet<>();
      for (Module module : runConfiguration.getModules()) {
        erlangTestModules.addAll(ErlangModulesUtil.getErlangModules(module, true));
      }
      erlangTestModules.addAll(erlangModules);
      erlangModules = erlangTestModules;
    }
    Set<String> notToInterpret = runConfiguration.getDebugOptions().getModulesNotToInterpret();
    List<String> moduleSourcePaths = new ArrayList<>(erlangModules.size());
    for (ErlangFile erlangModule : erlangModules) {
      ProgressManager.checkCanceled();
      VirtualFile file = erlangModule.getVirtualFile();
      if (file != null && !notToInterpret.contains(file.getNameWithoutExtension())) {
        moduleSourcePaths.add(PathUtil.getLocalPath(file));
      }
    }
    return moduleSourcePaths;
  }

  @Override
  public void sessionInitialized() {
    if (myEventListener != null) {
      myEventListener.attach(this);
    }
    if (myStartTargetCommand != null) {
      myStartTargetCommand.run();
    }
  }

  @NotNull
  @Override
  public ExecutionConsole createConsole() {
    ConsoleView consoleView = myRunningState.createConsoleView(myExecutionEnvironment.getExecutor());
    consoleView.attachToProcess(getProcessHandler());
    myErlangProcessHandler.startNotify();
    return consoleView;
  }

  @NotNull
  @Override
  public XBreakpointHandler<?> @NotNull [] getBreakpointHandlers() {
    return myBreakpointHandlers;
  }

  @NotNull
  @Override
  public XDebuggerEditorsProvider getEditorsProvider() {
    return new XDebuggerEditorsProvider() {
      @NotNull
      @Override
      public FileType getFileType() {
        return ErlangFileType.MODULE;
      }

      @NotNull
      @Override
      public Document createDocument(@NotNull Project project,
                                     @NotNull XExpression expression,
                                     @Nullable XSourcePosition sourcePosition,
                                     @NotNull EvaluationMode mode) {
        LightVirtualFile file = new LightVirtualFile("plain-text-erlang-debugger.txt", expression.getExpression());
        //noinspection ConstantConditions
        return FileDocumentManager.getInstance().getDocument(file);
      }
    };
  }

  @Override
  public void startStepOver(@Nullable XSuspendContext context) {
    failUnsentEvaluationsOfLastSuspendedProcess();
    ErlangUsageCounters.count(getSession().getProject(), ErlangUsageKey.DEBUG_STEP);
    myDebuggerNode.stepOver();
  }

  @Override
  public void startStepInto(@Nullable XSuspendContext context) {
    failUnsentEvaluationsOfLastSuspendedProcess();
    ErlangUsageCounters.count(getSession().getProject(), ErlangUsageKey.DEBUG_STEP);
    myDebuggerNode.stepInto();
  }

  @Override
  public void startStepOut(@Nullable XSuspendContext context) {
    failUnsentEvaluationsOfLastSuspendedProcess();
    ErlangUsageCounters.count(getSession().getProject(), ErlangUsageKey.DEBUG_STEP);
    myDebuggerNode.stepOut();
  }

  @Override
  public void stop() {
    if (myEventListener != null) {
      myEventListener.discard();
    }
    myDebuggerNode.stop();
    List<PendingEvaluation> pending;
    synchronized (this) {
      pending = new ArrayList<>(myEvaluations);
      myEvaluations.clear();
    }
    for (PendingEvaluation evaluation : pending) {
      evaluation.callback().errorOccurred("The debug session has stopped");
    }
  }

  @Override
  public void resume(@Nullable XSuspendContext context) {
    failUnsentEvaluationsOfLastSuspendedProcess();
    myDebuggerNode.resume();
  }

  @Override
  public void runToPosition(@NotNull XSourcePosition position, @Nullable XSuspendContext context) {
    ErlangSourcePosition target = ErlangSourcePosition.create(position);
    // the interpreter accepts a breakpoint on a line without code and never stops there
    VirtualFile file = position.getFile();
    if (file.getFileType() == ErlangFileType.MODULE && !ReadAction.compute(
      () -> ErlangLineBreakpointType.isLineBreakpointAvailable(file, position.getLine(), myLocationResolver.getProject()))) {
      getSession().reportMessage("Run to Cursor cannot stop at line " + (position.getLine() + 1) + " of " +
                                 target.getErlangModuleName() + ": the line has no executable code", MessageType.WARNING);
      // the platform has marked the session as resumed, but the process has not moved
      if (context != null) {
        getSession().positionReached(context);
      }
      return;
    }
    failUnsentEvaluationsOfLastSuspendedProcess();
    removeRunToPositionBreakpoint();
    synchronized (myRunToPositionLock) {
      // the target is recorded even under a user breakpoint, so that removing that breakpoint during the run keeps the stop
      myRunToPosition = target;
      // a user breakpoint on the line stops the process there already, and must outlive this run
      if (!myPositionToLineBreakpointMap.containsKey(target)) {
        myDebuggerNode.setBreakpoint(target.getErlangModuleName(), target.getLine());
      }
    }
    myDebuggerNode.resume();
  }

  private boolean isRunToPosition(@Nullable ErlangSourcePosition position) {
    synchronized (myRunToPositionLock) {
      return position != null && position.equals(myRunToPosition);
    }
  }

  private void removeRunToPositionBreakpoint() {
    synchronized (myRunToPositionLock) {
      ErlangSourcePosition target = myRunToPosition;
      myRunToPosition = null;
      if (target != null && !myPositionToLineBreakpointMap.containsKey(target)) {
        myDebuggerNode.removeBreakpoint(target.getErlangModuleName(), target.getLine());
      }
    }
  }

  @Nullable
  @Override
  protected ProcessHandler doGetProcessHandler() {
    return myErlangProcessHandler;
  }

  void addBreakpoint(XLineBreakpoint<ErlangLineBreakpointProperties> breakpoint) {
    ErlangSourcePosition breakpointPosition = getErlangSourcePosition(breakpoint);
    if (breakpointPosition == null) return;
    synchronized (myRunToPositionLock) {
      myPositionToLineBreakpointMap.put(breakpointPosition, breakpoint);
      // a second int:break on the line of the temporary breakpoint fails with break_exists
      if (breakpointPosition.equals(myRunToPosition)) return;
      myDebuggerNode.setBreakpoint(breakpointPosition.getErlangModuleName(), breakpointPosition.getLine());
    }
  }

  void removeBreakpoint(XLineBreakpoint<ErlangLineBreakpointProperties> breakpoint) {
    ErlangSourcePosition breakpointPosition = getErlangSourcePosition(breakpoint);
    if (breakpointPosition == null) return;
    synchronized (myRunToPositionLock) {
      myPositionToLineBreakpointMap.remove(breakpointPosition);
      // the temporary breakpoint still needs it, and removes it at the next suspend
      if (breakpointPosition.equals(myRunToPosition)) return;
      myDebuggerNode.removeBreakpoint(breakpointPosition.getErlangModuleName(), breakpointPosition.getLine());
    }
  }

  @Nullable
  private static ErlangSourcePosition getErlangSourcePosition(XLineBreakpoint<ErlangLineBreakpointProperties> breakpoint) {
    XSourcePosition sourcePosition = breakpoint.getSourcePosition();
    return sourcePosition != null ? ErlangSourcePosition.create(sourcePosition) : null;
  }

  private ErlangRunConfigurationBase<?> getRunConfiguration() {
    ErlangRunConfigurationBase<?> runConfig = (ErlangRunConfigurationBase) getSession().getRunProfile();
    assert runConfig != null;
    return runConfig;
  }

  @NotNull
  static StartedTarget startTarget(@NotNull ExecutionEnvironment environment,
                                   @NotNull ErlangRunningState runningState,
                                   @NotNull SetUp setUp) throws ExecutionException {
    ThreadingAssertions.assertBackgroundThread();
    ErlangRunConfigurationBase<?> runConfiguration = (ErlangRunConfigurationBase<?>) environment.getRunProfile();
    String remoteNodeName = null;
    String remoteCookie = null;
    ErlangRunningState.ErlangEntryPoint entryPoint = null;
    if (runningState instanceof ErlangRemoteDebugRunningState) {
      ErlangRemoteDebugRunConfiguration remoteConfiguration = (ErlangRemoteDebugRunConfiguration) runConfiguration;
      remoteNodeName = remoteConfiguration.getRemoteErlangNodeName();
      if (StringUtil.isEmptyOrSpaces(remoteNodeName)) {
        throw new ExecutionException("Bad run configuration: remote Erlang node is not specified.");
      }
      remoteCookie = remoteConfiguration.getCookie();
    }
    else {
      entryPoint = runningState.getDebugEntryPoint();
    }

    DeferredEventListener eventListener = new DeferredEventListener();
    ErlangDebuggerNode debuggerNode;
    try {
      debuggerNode = new ErlangDebuggerNode(eventListener);
    }
    catch (ErlangDebuggerNodeException e) {
      throw new ExecutionException(e);
    }

    OSProcessHandler erlangProcessHandler = null;
    try {
      // it's important to set modules to interpret before running the debug target
      debuggerNode.interpretModules(setUp.moduleSourcePaths());
      erlangProcessHandler = runDebugTarget(runningState, setUp, debuggerNode);

      Runnable startCommand;
      if (runningState instanceof ErlangRemoteDebugRunningState) {
        LOG.debug("Initializing remote node debugging.");
        LOG.debug("Remote node: " + remoteNodeName);
        LOG.debug("Cookie: " + remoteCookie);
        debuggerNode.debugRemoteNode(remoteNodeName, remoteCookie);
        startCommand = null;
      }
      else {
        LOG.debug("Initializing local debugging.");
        LOG.debug("Entry point: " + entryPoint.getModuleName() + ":" + entryPoint.getFunctionName() +
                  "(" + StringUtil.join(entryPoint.getArgsList(), ", ") + ")");
        ErlangRunningState.ErlangEntryPoint targetEntryPoint = entryPoint;
        startCommand = () -> debuggerNode.runDebugger(targetEntryPoint.getModuleName(),
                                                      targetEntryPoint.getFunctionName(),
                                                      targetEntryPoint.getArgsList());
      }
      LOG.debug("Debug target should now be running.");
      return new StartedTarget(runningState, setUp, debuggerNode, eventListener, erlangProcessHandler, startCommand);
    }
    catch (ExecutionException | RuntimeException | Error e) {
      LOG.debug("Failed to run debug target.", e);
      eventListener.discard();
      debuggerNode.stop();
      if (erlangProcessHandler != null) {
        // the handler is not start-notified yet, so destroyProcess() would not kill it
        erlangProcessHandler.getProcess().destroy();
      }
      throw e;
    }
  }

  @NotNull
  private static OSProcessHandler runDebugTarget(@NotNull ErlangRunningState runningState,
                                                 @NotNull SetUp setUp,
                                                 @NotNull ErlangDebuggerNode debuggerNode) throws ExecutionException {
    LOG.debug("Preparing to run debug target.");
    GeneralCommandLine commandLine = new GeneralCommandLine();
    ExecutionException exePathError = ReadAction.computeBlocking(() -> {
      try {
        runningState.setExePath(commandLine);
        return null;
      }
      catch (ExecutionException e) {
        return e;
      }
    });
    if (exePathError != null) {
      throw exePathError;
    }
    runningState.setWorkDirectory(commandLine);
    runningState.setEnvironment(commandLine);
    commandLine.addParameters("-pa", setUp.beamsDirectory().getPath());
    addDebugTargetParameters(commandLine, runningState, setUp.codePath(), debuggerNode.getLocalDebuggerPort());

    LOG.debug("Running debugger process. Command line (platform-independent): ");
    LOG.debug(commandLine.getCommandLineString());

    Process process = commandLine.createProcess();
    OSProcessHandler erlangProcessHandler = new OSProcessHandler(process, commandLine.getCommandLineString());
    stopDebuggerNodeOnTermination(erlangProcessHandler, debuggerNode);
    deleteBeamsOnTermination(erlangProcessHandler, setUp);

    LOG.debug("Debugger process started.");
    return erlangProcessHandler;
  }

  // what startTarget() started off the EDT; the session owns it once constructed, otherwise abort() cleans it up
  record StartedTarget(@NotNull ErlangRunningState runningState,
                       @NotNull SetUp setUp,
                       @NotNull ErlangDebuggerNode debuggerNode,
                       @NotNull DeferredEventListener eventListener,
                       @NotNull OSProcessHandler processHandler,
                       @Nullable Runnable startCommand) {
    void abort() {
      ThreadingAssertions.assertBackgroundThread();
      eventListener.discard();
      debuggerNode.stop();
      // the handler is not start-notified yet, so destroyProcess() would not kill it
      processHandler.getProcess().destroy();
      setUp.deleteDirectories();
    }
  }

  // buffers debugger events that arrive after the node starts on a background thread and before sessionInitialized()
  // attaches ErlangXDebugProcess once the session owns it, and drops them if startup fails or stops early
  static final class DeferredEventListener implements ErlangDebuggerEventListener {
    private final Queue<Consumer<ErlangDebuggerEventListener>> myPending = new ArrayDeque<>();
    private ErlangDebuggerEventListener myDelegate;
    private boolean myClosed;

    void attach(@NotNull ErlangDebuggerEventListener delegate) {
      while (true) {
        Consumer<ErlangDebuggerEventListener> event;
        synchronized (this) {
          if (myClosed) return;
          event = myPending.poll();
          if (event == null) {
            myDelegate = delegate;
            return;
          }
        }
        event.accept(delegate);
      }
    }

    synchronized void discard() {
      myClosed = true;
      myDelegate = null;
      myPending.clear();
    }

    private void dispatch(@NotNull Consumer<ErlangDebuggerEventListener> event) {
      ErlangDebuggerEventListener delegate;
      synchronized (this) {
        if (myClosed) return;
        delegate = myDelegate;
        if (delegate == null) {
          myPending.add(event);
          return;
        }
      }
      event.accept(delegate);
    }

    @Override
    public void debuggerStarted() {
      dispatch(ErlangDebuggerEventListener::debuggerStarted);
    }

    @Override
    public void failedToInterpretModules(String nodeName, List<String> modules) {
      dispatch(listener -> listener.failedToInterpretModules(nodeName, modules));
    }

    @Override
    public void failedToDebugRemoteNode(String nodeName, String error) {
      dispatch(listener -> listener.failedToDebugRemoteNode(nodeName, error));
    }

    @Override
    public void unknownMessage(String messageText) {
      dispatch(listener -> listener.unknownMessage(messageText));
    }

    @Override
    public void failedToReceiveMessage(String error) {
      dispatch(listener -> listener.failedToReceiveMessage(error));
    }

    @Override
    public void failedToSetBreakpoint(String module, int line, String errorMessage) {
      dispatch(listener -> listener.failedToSetBreakpoint(module, line, errorMessage));
    }

    @Override
    public void breakpointIsSet(String module, int line) {
      dispatch(listener -> listener.breakpointIsSet(module, line));
    }

    @Override
    public void breakpointReached(OtpErlangPid pid, List<ErlangProcessSnapshot> snapshots) {
      dispatch(listener -> listener.breakpointReached(pid, snapshots));
    }

    @Override
    public void debuggerStopped() {
      dispatch(ErlangDebuggerEventListener::debuggerStopped);
    }

    @Override
    public void handleEvaluationResponse(OtpErlangObject response) {
      dispatch(listener -> listener.handleEvaluationResponse(response));
    }

    @Override
    public void evaluationFailed(String errorMessage) {
      dispatch(listener -> listener.evaluationFailed(errorMessage));
    }
  }

  static void addDebugTargetParameters(@NotNull GeneralCommandLine commandLine,
                                       @NotNull ErlangRunningState runningState,
                                       @NotNull List<String> codePath,
                                       int debuggerPort) throws ExecutionException {
    commandLine.addParameters(codePath);
    runningState.setErlangFlags(commandLine);
    commandLine.addParameters("-run", "debugnode", "main", String.valueOf(debuggerPort));
    runningState.setNoShellMode(commandLine);
    runningState.setStopErlang(commandLine);
    runningState.setExtraArguments(commandLine);
  }

  // a debug target that exits before connecting (e.g. a user flag fails at boot) must not leave the debugger node waiting
  static void stopDebuggerNodeOnTermination(@NotNull ProcessHandler processHandler, @NotNull ErlangDebuggerNode debuggerNode) {
    processHandler.addProcessListener(new ProcessListener() {
      @Override
      public void processTerminated(@NotNull ProcessEvent event) {
        debuggerNode.stop();
      }
    });
  }

  // the beams are copied for one session, so they must not stay in the temp directory after it
  static void deleteBeamsOnTermination(@NotNull ProcessHandler processHandler, @NotNull SetUp setUp) {
    processHandler.addProcessListener(new ProcessListener() {
      @Override
      public void processTerminated(@NotNull ProcessEvent event) {
        // the listeners of the session and the console come after this one
        ApplicationManager.getApplication().executeOnPooledThread(setUp::deleteDirectories);
      }
    });
  }

  @NotNull
  private static File setUpErlangDebuggerCodePath(@NotNull String beamSubdir) throws ExecutionException {
    LOG.debug("Setting up debugger environment.");
    File tempDirectory = null;
    try {
      String[] beams = {"debugnode.beam", "remote_debugger.beam", "remote_debugger_listener.beam", "remote_debugger_notifier.beam"};
      tempDirectory = FileUtil.createTempDirectory("intellij_erlang_debugger_", null);
      LOG.debug("Debugger beams will be put to: " + tempDirectory.getPath());
      LOG.debug("Using beam files from: " + beamSubdir + " directory");
      for (String beam : beams) {
        copyBeamTo(beamSubdir, beam, tempDirectory);
      }
      LOG.debug("Debugger beams were copied successfully.");
      return tempDirectory;
    }
    catch (IOException e) {
      if (tempDirectory != null) {
        FileUtil.delete(tempDirectory);
      }
      throw new ExecutionException("Failed to setup debugger environment: " + e.getMessage(), e);
    }
  }

  private static @NotNull String resolveBeamDirectory(@NotNull Module module) {
    return ErlangSdkType.getRelease(module).getBundledBeamDirectory();
  }

  private static void copyBeamTo(String prefix, String beamName, File directory) throws IOException {
    try (var inputStream = ResourceUtil.getResourceAsStream(ErlangXDebugProcess.class.getClassLoader(),
                                                            "/debugger/beams/" + prefix, beamName)) {
      if (inputStream == null) {
        throw new IOException("Failed to locate debugger module: " + beamName);
      }
      try (BufferedOutputStream outputStream = new BufferedOutputStream(new FileOutputStream(new File(directory, beamName)))) {
        FileUtil.copy(inputStream, outputStream);
      }
    }
  }
}
