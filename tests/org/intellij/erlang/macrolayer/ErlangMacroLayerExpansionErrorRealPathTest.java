package org.intellij.erlang.macrolayer;

import com.intellij.lang.annotation.AnnotationBuilder;
import com.intellij.lang.annotation.AnnotationHolder;
import com.intellij.lang.annotation.HighlightSeverity;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.editor.Document;
import com.intellij.openapi.progress.ProcessCanceledException;
import com.intellij.openapi.progress.ProgressManager;
import com.intellij.openapi.progress.util.ProgressIndicatorBase;
import com.intellij.openapi.util.Computable;
import com.intellij.openapi.util.TextRange;
import com.intellij.psi.PsiDocumentManager;
import com.intellij.psi.PsiFile;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.PlatformTestUtil;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.lang.reflect.Proxy;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.Future;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;

import static org.intellij.erlang.macrolayer.LayerTestSupport.descriptor;

/**
 * The expansion-error pass on the path the daemon takes: collected on one thread, computed on a pooled thread under an
 * indicator (a non-blocking read action, without the switch that lets tests build on the UI thread), applied only to
 * the text it was computed for.
 */
public class ErlangMacroLayerExpansionErrorRealPathTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final String TEXT = "-module(c5).\n-export([f/0]).\n-define(A, ?B).\n-define(B, ?A).\nf() -> ?A.\n";

  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return descriptor();
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    setUpProjectSdk();
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    // not typing: the pass may build at once
    ErlangMacroLayer.setQuietMillisForTests(0, getTestRootDisposable());
  }

  private ErlangMacroLayerExpansionErrorAnnotator.Result annotateOnAPooledThread(ErlangMacroLayerExpansionErrorAnnotator a,
                                                                               ErlangMacroLayerExpansionErrorAnnotator.Info info) throws Exception {
    // the UI thread keeps dispatching while it waits: the pooled computation may need it (a document commit)
    return PlatformTestUtil.waitForFuture(ApplicationManager.getApplication().executeOnPooledThread(
      () -> ProgressManager.getInstance().runProcess(() -> a.doAnnotate(info), new ProgressIndicatorBase())), 60_000);
  }

  private static List<String> apply(ErlangMacroLayerExpansionErrorAnnotator a, PsiFile f, ErlangMacroLayerExpansionErrorAnnotator.Result r) {
    List<String> calls = new ArrayList<>();
    AnnotationHolder holder = (AnnotationHolder)Proxy.newProxyInstance(AnnotationHolder.class.getClassLoader(), new Class[]{AnnotationHolder.class},
      (proxy, method, args) -> {
        calls.add(method.getName());
        throw new AssertionError("an annotation was applied: " + method.getName());
      });
    try {
      a.apply(f, r, holder);
    }
    catch (AssertionError e) {
      return calls;
    }
    return calls;
  }

  public void testComputedOnAPooledThreadUnderAnIndicator() throws Exception {
    PsiFile f = myFixture.addFileToProject("rp/c5.erl", TEXT);
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    ErlangMacroLayerExpansionErrorAnnotator a = new ErlangMacroLayerExpansionErrorAnnotator();
    ErlangMacroLayerExpansionErrorAnnotator.Info info = ApplicationManager.getApplication().runReadAction(
      (com.intellij.openapi.util.Computable<ErlangMacroLayerExpansionErrorAnnotator.Info>)() -> a.collectInformation(f));
    assertNotNull("collected", info);
    ErlangMacroLayerExpansionErrorAnnotator.Result r = annotateOnAPooledThread(a, info);
    assertNotNull("computed", r);
    assertEquals(1, r.problems().size());
    assertTrue(r.problems().get(0).message(), r.problems().get(0).message().contains("circular macro 'A'"));
  }

  public void testNothingAppliedAfterTheDocumentChanged() throws Exception {
    PsiFile f = myFixture.addFileToProject("rp/c6.erl", TEXT.replace("c5", "c6"));
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    ErlangMacroLayerExpansionErrorAnnotator a = new ErlangMacroLayerExpansionErrorAnnotator();
    ErlangMacroLayerExpansionErrorAnnotator.Info info = ApplicationManager.getApplication().runReadAction(
      (com.intellij.openapi.util.Computable<ErlangMacroLayerExpansionErrorAnnotator.Info>)() -> a.collectInformation(f));
    assertNotNull(info);
    ErlangMacroLayerExpansionErrorAnnotator.Result r = annotateOnAPooledThread(a, info);
    assertNotNull(r);
    assertFalse("there is something to apply", r.problems().isEmpty());
    Document d = PsiDocumentManager.getInstance(getProject()).getDocument(f);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> d.insertString(0, "%% changed\n"));
    PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
    assertEquals("nothing applied to a text the problems were not computed for", List.of(), apply(a, f, r));
  }

  private ErlangFile addFile(String name, String text) {
    PsiFile f = myFixture.addFileToProject("rp/" + name, text);
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    return (ErlangFile)f;
  }

  private static ErlangMacroLayerExpansionErrorAnnotator.Info collect(ErlangMacroLayerExpansionErrorAnnotator a, PsiFile f) {
    return ApplicationManager.getApplication().runReadAction((Computable<ErlangMacroLayerExpansionErrorAnnotator.Info>)() -> a.collectInformation(f));
  }

  /** The annotations the holder is asked for, as "message range"; every builder call is answered. */
  private static List<String> annotations(ErlangMacroLayerExpansionErrorAnnotator a, PsiFile f, ErlangMacroLayerExpansionErrorAnnotator.Result r) {
    List<String> created = new ArrayList<>();
    String[] current = new String[2];
    AnnotationBuilder builder = (AnnotationBuilder)Proxy.newProxyInstance(AnnotationBuilder.class.getClassLoader(), new Class[]{AnnotationBuilder.class},
      (proxy, method, args) -> {
        if (method.getName().equals("range")) current[1] = String.valueOf(args[0]);
        else if (method.getName().equals("create")) created.add(current[0] + " " + current[1]);
        else throw new AssertionError("unexpected call: " + method.getName());
        return method.getReturnType().isInstance(proxy) ? proxy : null;
      });
    AnnotationHolder holder = (AnnotationHolder)Proxy.newProxyInstance(AnnotationHolder.class.getClassLoader(), new Class[]{AnnotationHolder.class},
      (proxy, method, args) -> {
        if (!method.getName().equals("newAnnotation")) throw new AssertionError("unexpected call: " + method.getName());
        assertEquals(HighlightSeverity.ERROR, args[0]);
        current[0] = (String)args[1];
        return builder;
      });
    a.apply(f, r, holder);
    return created;
  }

  /**
   * Runs the pass on a pooled thread under an indicator as a passive query, which the layer refuses a table while the
   * file is typed in; the thread is kept in {@code thread}. A cancellation is returned, not thrown, with the interrupt
   * flag of the thread (which is then cleared).
   */
  private static Future<Object> annotateAsPassiveQuery(ErlangMacroLayerExpansionErrorAnnotator a, ErlangMacroLayerExpansionErrorAnnotator.Info info,
                                                       AtomicReference<Thread> thread) {
    return ApplicationManager.getApplication().executeOnPooledThread(
      () -> ProgressManager.getInstance().runProcess(() -> ErlangMacroLayer.computeAsPassiveQueryForTests(() -> {
        thread.set(Thread.currentThread());
        try {
          return (Object)a.doAnnotate(info);
        }
        catch (ProcessCanceledException e) {
          return List.of(e, Thread.interrupted());
        }
      }), new ProgressIndicatorBase()));
  }

  private static List<String> skipped() {
    return ErlangMacroLayerLog.events().stream().filter(e -> e.kind().equals("SKIPPED")).map(e -> e.reason() + " " + e.trigger()).toList();
  }

  /** A key press in the file: the layer's listener marks the document as just changed. */
  private void type(PsiFile f) {
    ErlangMacroLayerRetention.getInstance(getProject());
    Document d = PsiDocumentManager.getInstance(getProject()).getDocument(f);
    assertNotNull(d);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> d.insertString(0, "%% typed\n"));
    PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
  }

  public void testNothingCollectedWhenTheLayerIsOff() {
    ErlangFile f = addFile("off.erl", TEXT.replace("c5", "off"));
    ErlangMacroLayerExpansionErrorAnnotator a = new ErlangMacroLayerExpansionErrorAnnotator();
    assertNotNull("collected with the layer on", collect(a, f));
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, getTestRootDisposable());
    assertNull("nothing collected with the layer off", collect(a, f));
    assertNull("nothing collected with the layer off", ApplicationManager.getApplication().runReadAction(
      (Computable<ErlangMacroLayerExpansionErrorAnnotator.Info>)() -> a.collectInformation(f, myFixture.getEditor(), false)));
  }

  public void testNothingCollectedForAHeader() {
    PsiFile h = myFixture.addFileToProject("rp/h.hrl", "-define(A, ?B).\n-define(B, ?A).\n-define(C, ?A).\n");
    assertNull("a header is not a layer file", collect(new ErlangMacroLayerExpansionErrorAnnotator(), h));
  }

  public void testNothingCollectedForAFileWithoutMacros() {
    ErlangMacroLayer.setEdtBuildForTests(true, getTestRootDisposable());
    ErlangMacroLayerExpansionErrors.setChecksPlainFormsForTests(false, getTestRootDisposable());
    ErlangMacroLayerExpansionErrorAnnotator a = new ErlangMacroLayerExpansionErrorAnnotator();
    ErlangFile plain = addFile("plain.erl", "-module(plain).\n-export([f/0]).\nf() -> ok.\n");
    assertNotNull(ErlangMacroLayer.table(plain));
    assertNull("nothing to check in a file without macros", collect(a, plain));
    ErlangFile circular = addFile("circular.erl", TEXT.replace("c5", "circular"));
    assertNotNull(ErlangMacroLayer.table(circular));
    assertNotNull("a file with a circular macro is collected", collect(a, circular));
  }

  public void testCollectedInfoHasTheStampOfTheFile() {
    ErlangFile f = addFile("st.erl", TEXT.replace("c5", "st"));
    ErlangMacroLayerExpansionErrorAnnotator.Info info = collect(new ErlangMacroLayerExpansionErrorAnnotator(), f);
    assertNotNull(info);
    assertSame(f, info.file());
    assertEquals(f.getModificationStamp(), info.stamp());
  }

  public void testNothingAnnotatedWithoutInfo() {
    assertNull(new ErlangMacroLayerExpansionErrorAnnotator().doAnnotate(null));
  }

  public void testComputedInPlaceOnTheUiThreadWhenBuildsAreAllowedThere() {
    ErlangMacroLayer.setEdtBuildForTests(true, getTestRootDisposable());
    ErlangFile f = addFile("edt.erl", TEXT.replace("c5", "edt"));
    ErlangMacroLayerExpansionErrorAnnotator a = new ErlangMacroLayerExpansionErrorAnnotator();
    ErlangMacroLayerExpansionErrorAnnotator.Result r = a.doAnnotate(new ErlangMacroLayerExpansionErrorAnnotator.Info(f, f.getModificationStamp()));
    assertNotNull(r);
    assertEquals(f.getModificationStamp(), r.stamp());
    assertEquals(1, r.problems().size());
    assertTrue(r.problems().get(0).message(), r.problems().get(0).message().contains("circular macro 'A'"));
    assertEquals(List.of(r.problems().get(0).message() + " " + r.problems().get(0).range()), annotations(a, f, r));
  }

  public void testNoResultOnTheUiThreadWithoutATable() throws Exception {
    ErlangMacroLayer.setQuietMillisForTests(2000, getTestRootDisposable());
    ErlangFile f = addFile("notable.erl", TEXT.replace("c5", "notable"));
    ErlangMacroLayerExpansionErrorAnnotator a = new ErlangMacroLayerExpansionErrorAnnotator();
    ErlangMacroLayerExpansionErrorAnnotator.Info info = new ErlangMacroLayerExpansionErrorAnnotator.Info(f, f.getModificationStamp());
    int tables = ErlangMacroLayer.TABLES_BUILT.get();
    // on the UI thread the layer builds no table: the pass gives up at once, it does not wait there
    long t0 = System.currentTimeMillis();
    assertNull(a.doAnnotate(info));
    long elapsed = System.currentTimeMillis() - t0;
    assertTrue("gave up without waiting the quiet time: " + elapsed, elapsed < 2000);
    assertEquals("no table built on the UI thread", tables, ErlangMacroLayer.TABLES_BUILT.get());
    ErlangMacroLayerExpansionErrorAnnotator.Result r = annotateOnAPooledThread(a, info);
    assertNotNull("computed on a pooled thread", r);
    assertEquals(1, r.problems().size());
  }

  public void testWaitsTheQuietTimeOnceWhenRefusedWhileTyped() throws Exception {
    ErlangMacroLayer.setQuietMillisForTests(2000, getTestRootDisposable());
    ErlangFile f = addFile("retry.erl", TEXT.replace("c5", "retry"));
    type(f);
    ErlangMacroLayerExpansionErrorAnnotator.Info info = new ErlangMacroLayerExpansionErrorAnnotator.Info(f, f.getModificationStamp());
    ErlangMacroLayerLog.enableForTests(true);
    try {
      ErlangMacroLayerLog.reset();
      long t0 = System.currentTimeMillis();
      Object r = PlatformTestUtil.waitForFuture(annotateAsPassiveQuery(new ErlangMacroLayerExpansionErrorAnnotator(), info, new AtomicReference<>()), 60_000);
      long elapsed = System.currentTimeMillis() - t0;
      assertTrue(String.valueOf(r), r instanceof ErlangMacroLayerExpansionErrorAnnotator.Result);
      List<ErlangMacroLayerExpansionErrors.Problem> problems = ((ErlangMacroLayerExpansionErrorAnnotator.Result)r).problems();
      assertEquals(1, problems.size());
      assertTrue(problems.get(0).message(), problems.get(0).message().contains("circular macro 'A'"));
      assertEquals("refused once while typed", List.of("typing table"), skipped());
      assertTrue("waited the quiet time: " + elapsed, elapsed >= 2000);
    }
    finally {
      ErlangMacroLayerLog.enableForTests(false);
    }
  }

  public void testGivesUpAfterThreeRefusalsWhileStillTyped() throws Exception {
    ErlangMacroLayer.setQuietMillisForTests(200, getTestRootDisposable());
    ErlangFile f = addFile("giveup.erl", TEXT.replace("c5", "giveup"));
    type(f);
    Document d = PsiDocumentManager.getInstance(getProject()).getDocument(f);
    ErlangMacroLayerExpansionErrorAnnotator.Info info = new ErlangMacroLayerExpansionErrorAnnotator.Info(f, f.getModificationStamp());
    ErlangMacroLayerLog.enableForTests(true);
    AtomicBoolean typing = new AtomicBoolean(true);
    // the user keeps typing: the document is marked as changed more often than the quiet time
    Future<?> typist = ApplicationManager.getApplication().executeOnPooledThread(() -> {
      while (typing.get()) {
        ErlangMacroLayerCopies.documentChanged(d);
        try {
          Thread.sleep(10);
        }
        catch (InterruptedException e) {
          return;
        }
      }
    });
    try {
      ErlangMacroLayerLog.reset();
      long t0 = System.currentTimeMillis();
      assertNull(PlatformTestUtil.waitForFuture(annotateAsPassiveQuery(new ErlangMacroLayerExpansionErrorAnnotator(), info, new AtomicReference<>()), 60_000));
      long elapsed = System.currentTimeMillis() - t0;
      assertEquals("three attempts, each refused", List.of("typing table", "typing table", "typing table"), skipped());
      assertTrue("waited the quiet time twice: " + elapsed, elapsed >= 400);
    }
    finally {
      typing.set(false);
      typist.get();
      ErlangMacroLayerLog.enableForTests(false);
    }
  }

  public void testAnInterruptedWaitIsACancellation() throws Exception {
    ErlangMacroLayer.setQuietMillisForTests(60_000, getTestRootDisposable());
    ErlangFile f = addFile("intr.erl", TEXT.replace("c5", "intr"));
    type(f);
    ErlangMacroLayerExpansionErrorAnnotator.Info info = new ErlangMacroLayerExpansionErrorAnnotator.Info(f, f.getModificationStamp());
    ErlangMacroLayerLog.enableForTests(true);
    try {
      ErlangMacroLayerLog.reset();
      AtomicReference<Thread> thread = new AtomicReference<>();
      long t0 = System.currentTimeMillis();
      Future<Object> task = annotateAsPassiveQuery(new ErlangMacroLayerExpansionErrorAnnotator(), info, thread);
      // refused once; the pass now waits the quiet time (a minute), which the interrupt ends
      while (skipped().isEmpty()) {
        assertFalse("the pass ended before it was refused", task.isDone());
        PlatformTestUtil.dispatchAllInvocationEventsInIdeEventQueue();
        Thread.sleep(5);
      }
      thread.get().interrupt();
      Object r = PlatformTestUtil.waitForFuture(task, 30_000);
      assertTrue("did not wait the quiet time", System.currentTimeMillis() - t0 < 30_000);
      assertTrue(String.valueOf(r), r instanceof List<?> l && l.size() == 2 && l.get(0) instanceof ProcessCanceledException);
      Throwable cause = ((ProcessCanceledException)((List<?>)r).get(0)).getCause();
      assertTrue(String.valueOf(cause), cause instanceof InterruptedException);
      assertEquals("the interrupt flag is set again", Boolean.TRUE, ((List<?>)r).get(1));
      assertEquals(List.of("typing table"), skipped());
    }
    finally {
      ErlangMacroLayerLog.enableForTests(false);
    }
  }

  public void testNoProblemsForAStaleStamp() {
    ErlangMacroLayer.setEdtBuildForTests(true, getTestRootDisposable());
    ErlangFile f = addFile("stale.erl", TEXT.replace("c5", "stale"));
    long stale = f.getModificationStamp() - 1;
    ErlangMacroLayerExpansionErrorAnnotator.Result r =
      new ErlangMacroLayerExpansionErrorAnnotator().doAnnotate(new ErlangMacroLayerExpansionErrorAnnotator.Info(f, stale));
    assertNotNull(r);
    assertEquals(stale, r.stamp());
    assertEquals(List.of(), r.problems());
  }

  public void testNoProblemsForADeletedFile() {
    ErlangMacroLayer.setEdtBuildForTests(true, getTestRootDisposable());
    ErlangFile f = addFile("gone.erl", TEXT.replace("c5", "gone"));
    ErlangMacroLayerExpansionErrorAnnotator.Info info = new ErlangMacroLayerExpansionErrorAnnotator.Info(f, f.getModificationStamp());
    WriteCommandAction.runWriteCommandAction(getProject(), () -> f.delete());
    assertFalse(f.isValid());
    ErlangMacroLayerExpansionErrorAnnotator.Result r = new ErlangMacroLayerExpansionErrorAnnotator().doAnnotate(info);
    assertNotNull(r);
    assertEquals(List.of(), r.problems());
  }

  public void testNothingAppliedWithoutAResult() {
    ErlangFile f = addFile("nores.erl", TEXT.replace("c5", "nores"));
    assertEquals(List.of(), annotations(new ErlangMacroLayerExpansionErrorAnnotator(), f, null));
  }

  public void testAProblemBeyondTheEndOfTheFileIsSkipped() {
    ErlangFile f = addFile("beyond.erl", TEXT.replace("c5", "beyond"));
    int length = f.getTextLength();
    ErlangMacroLayerExpansionErrorAnnotator.Result r = new ErlangMacroLayerExpansionErrorAnnotator.Result(f.getModificationStamp(), List.of(
      new ErlangMacroLayerExpansionErrors.Problem(new TextRange(length - 5, length + 1), "beyond"),
      new ErlangMacroLayerExpansionErrors.Problem(new TextRange(length - 5, length), "at the end")));
    assertEquals(List.of("at the end " + new TextRange(length - 5, length)), annotations(new ErlangMacroLayerExpansionErrorAnnotator(), f, r));
  }

  public void testInfoNeedsAFile() {
    try {
      new ErlangMacroLayerExpansionErrorAnnotator.Info(null, 0);
      fail("an info without a file");
    }
    catch (IllegalArgumentException expected) {
    }
  }

  public void testResultNeedsProblems() {
    try {
      new ErlangMacroLayerExpansionErrorAnnotator.Result(0, null);
      fail("a result without a list of problems");
    }
    catch (IllegalArgumentException expected) {
    }
  }
}
