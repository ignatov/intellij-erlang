package org.intellij.erlang.macrolayer;

import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.application.ReadAction;
import com.intellij.openapi.application.WriteAction;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.editor.Document;
import com.intellij.openapi.progress.EmptyProgressIndicator;
import com.intellij.openapi.progress.ProgressManager;
import com.intellij.openapi.projectRoots.ProjectJdkTable;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.roots.ProjectRootManager;
import com.intellij.psi.PsiDocumentManager;
import com.intellij.psi.PsiFile;
import com.intellij.psi.impl.source.PsiFileImpl;
import com.intellij.testFramework.LightProjectDescriptor;
import org.intellij.erlang.parser.macro.ErlangMacroExpander;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Future;

import static org.intellij.erlang.macrolayer.LayerTestSupport.*;

/**
 * Round 5, fix 5: the table of a file is checked against its header trackers once per change, not on every question,
 * and computed once per edit however many threads ask at the same time.
 */
public class ErlangMacroLayerTableTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return descriptor();
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    setUpProjectSdk();
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
  }

  private PsiFile includer() {
    myFixture.addFileToProject("tt/h1.hrl", "-define(H1(X), X = 1).\n-include(\"h2.hrl\").\n");
    myFixture.addFileToProject("tt/h2.hrl", "-define(H2, ok).\n");
    myFixture.addFileToProject("tt/h3.hrl", "-define(H3(A), {A}).\n");
    return myFixture.addFileToProject("tt/a.erl", "-module(a).\n-include(\"h1.hrl\").\n-include(\"h3.hrl\").\n-export([f/0]).\n" +
                                                  "f() -> ?H1(Z), {Z, ?H2, ?H3(Z)}.\n");
  }

  public void testNoHeaderCheckWhileNothingChanges() throws Exception {
    PsiFile f = includer();
    inBackground(() -> ErlangMacroLayer.table((ErlangFile)f));
    long checks0 = ErlangMacroLayerRetention.DIRECTIVE_CHECKS.get();
    inBackground(() -> {
      for (int i = 0; i < 1000; i++) assertNotNull(ErlangMacroLayer.table((ErlangFile)f));
      return null;
    });
    assertEquals("header tracker checks for 1,000 questions without a change", 0, ErlangMacroLayerRetention.DIRECTIVE_CHECKS.get() - checks0);
    // a change elsewhere: the trackers are asked once, and the table stays
    int tables0 = ErlangMacroLayer.TABLES_BUILT.get();
    PsiFile other = myFixture.addFileToProject("tt/other.erl", "-module(other).\n");
    edit(other, "%% x\n");
    long checks1 = ErlangMacroLayerRetention.DIRECTIVE_CHECKS.get();
    inBackground(() -> {
      for (int i = 0; i < 1000; i++) assertNotNull(ErlangMacroLayer.table((ErlangFile)f));
      return null;
    });
    assertEquals("one check per header after a change elsewhere", 3, ErlangMacroLayerRetention.DIRECTIVE_CHECKS.get() - checks1);
    assertEquals("no new table after a change elsewhere", tables0, ErlangMacroLayer.TABLES_BUILT.get());
  }

  public void testOneTableBuildPerEditForConcurrentAskers() throws Exception {
    ErlangMacroLayer.setQuietMillisForTests(0, getTestRootDisposable()); // the askers come after the user paused
    PsiFile f = includer();
    inBackground(() -> ErlangMacroLayer.table((ErlangFile)f));
    for (int round = 0; round < 5; round++) {
      edit(f, "%% edit " + round + "\n");
      int tables0 = ErlangMacroLayer.TABLES_BUILT.get();
      CountDownLatch start = new CountDownLatch(1);
      List<Future<?>> futures = new ArrayList<>();
      for (int i = 0; i < 8; i++) {
        futures.add(ApplicationManager.getApplication().executeOnPooledThread(() -> {
          start.await();
          return ProgressManager.getInstance().runProcess(() -> ReadAction.compute(() -> ErlangMacroLayer.table((ErlangFile)f)),
                                                          new EmptyProgressIndicator());
        }));
      }
      start.countDown();
      for (Future<?> x : futures) assertNotNull(x.get());
      assertEquals("table builds for 8 threads after edit " + round, 1, ErlangMacroLayer.TABLES_BUILT.get() - tables0);
    }
  }

  public void testIncludeCycleRefusesTable() throws Exception {
    // erlc: "include too deep"; the layer gives the file master's behaviour
    myFixture.addFileToProject("cy/c1.hrl", "-define(C1, 1).\n-include(\"c2.hrl\").\n");
    myFixture.addFileToProject("cy/c2.hrl", "-define(C2, 2).\n-include(\"c1.hrl\").\n");
    PsiFile f = myFixture.addFileToProject("cy/a.erl", "-module(a).\n-include(\"c1.hrl\").\n-define(OWN, 3).\n");
    List<Object> r = inBackground(() -> {
      ErlangMacroLayer.Table t = ErlangMacroLayer.table((ErlangFile)f, true);
      assertNotNull(t);
      return List.of(String.valueOf(t.refusal), t.names.isEmpty(), t.headers.stream().map(h -> h.getName()).toList());
    });
    assertEquals(List.of("include-cycle", true, List.of("c1.hrl", "c2.hrl")), r);
  }

  public void testIncludeDepthRefusesTable() throws Exception {
    int depth = 35;
    for (int i = 0; i < depth; i++) {
      String next = i + 1 < depth ? "-include(\"d" + (i + 1) + ".hrl\").\n" : "";
      myFixture.addFileToProject("dp/d" + i + ".hrl", "-define(D" + i + ", " + i + ").\n" + next);
    }
    PsiFile f = myFixture.addFileToProject("dp/a.erl", "-module(a).\n-include(\"d0.hrl\").\n");
    List<Object> r = inBackground(() -> {
      ErlangMacroLayer.Table t = ErlangMacroLayer.table((ErlangFile)f, true);
      assertNotNull(t);
      return List.of(String.valueOf(t.refusal), t.names.isEmpty(), t.headers.size());
    });
    // the 34th header of the chain has 33 headers above it, more than MAX_DEPTH: the 33 above it are the visited ones
    assertEquals(List.of("include-depth", true, 33), r);
  }

  public void testMissingIncludeInHeader() throws Exception {
    myFixture.addFileToProject("mh/h.hrl", "-define(X, 1).\n-include(\"nothere.hrl\").\n-define(Y, ?FROM_MISSING).\n");
    PsiFile f = myFixture.addFileToProject("mh/a.erl", "-module(a).\n-include(\"h.hrl\").\n-export([f/0]).\nf() -> ?X.\n");
    List<Object> r = inBackground(() -> {
      ErlangMacroLayer.Table t = ErlangMacroLayer.table((ErlangFile)f, true);
      assertNotNull(t);
      return List.of(String.valueOf(t.refusal), t.missingInclude, t.names.containsAll(List.of("X", "Y")), t.usesUnseen.contains("Y"),
                     t.usesUnseen.contains("X"), t.headers.stream().map(h -> h.getName()).toList());
    });
    assertEquals(List.of("null", true, true, true, false, List.of("h.hrl")), r);
  }

  public void testNameWithoutDefinitionIsNotPlain() throws Exception {
    PsiFile f = myFixture.addFileToProject("np/a.erl", "-module(a).\n");
    ErlangMacroLayer.Table t = new ErlangMacroLayer.Table(null, new Object[0], ErlangMacroLayerTables.includeTracker((ErlangFile)f), null);
    t.names.addAll(List.of("NOSHAPE", "EMPTY"));
    Map<String, List<ErlangMacroExpander.DefineShape>> shapes = new HashMap<>();
    shapes.put("EMPTY", List.of());
    ErlangMacroLayerTables.classify(t, shapes, Set.of());
    assertEquals(Set.of("NOSHAPE", "EMPTY"), t.nonPlain);
    assertEquals(Set.of(), t.usesUnseen);
  }

  public void testIncludeTrackerOnUiThreadAnswersUncheckedStamps() {
    ErlangMacroLayer.setEdtBuildForTests(false, getTestRootDisposable());
    PsiFile f = myFixture.addFileToProject("ui/a.erl", "-module(a).\n");
    assertTrue(ApplicationManager.getApplication().isDispatchThread());
    ErlangMacroLayerTables.IncludeTracker tracker = ErlangMacroLayerTables.includeTracker((ErlangFile)f);
    assertSame(tracker, ErlangMacroLayerTables.includeTracker((ErlangFile)f));
    long first = tracker.getModificationCount();
    long second = tracker.getModificationCount();
    assertTrue("an unchecked stamp is negative: " + first, first < 0);
    assertTrue("each unchecked stamp differs: " + first + " " + second, second < first);
  }

  public void testNoReadAccessGivesNoLayerFile() throws Exception {
    PsiFile f = myFixture.addFileToProject("nr/a.erl", "-module(a).\n");
    assertSame(f, inBackground(() -> ErlangMacroLayerTables.layerFile(f)));
    List<Object> r = waitForTask(ApplicationManager.getApplication().executeOnPooledThread(
      () -> List.<Object>of(ErlangMacroLayerTables.noReadAccess(), String.valueOf(ErlangMacroLayerTables.layerFile(f)))));
    assertEquals(List.of(true, "null"), r);
  }

  public void testHeaderTableAfterSdkReleaseChange() throws Exception {
    ProjectRootManager rootManager = ProjectRootManager.getInstance(getProject());
    Sdk prevSdk = rootManager.getProjectSdk();
    Sdk sdk25 = ErlangSdkType.createMockSdk("testData/mockSdk-R25/", ErlangSdkRelease.V_25_0);
    Sdk sdk27 = ErlangSdkType.createMockSdk("testData/mockSdk-R27/", ErlangSdkRelease.V_27_0);
    WriteAction.run(() -> {
      ProjectJdkTable.getInstance().addJdk(sdk25, getTestRootDisposable());
      ProjectJdkTable.getInstance().addJdk(sdk27, getTestRootDisposable());
    });
    try {
      WriteAction.run(() -> rootManager.setProjectSdk(sdk25));
      myFixture.addFileToProject("sdk/h1.hrl", "-include(\"h2.hrl\").\n");
      PsiFile h2 = myFixture.addFileToProject("sdk/h2.hrl", "-define(A, \"\\^1\").\n-define(B, \"x\").\n");
      PsiFileImpl h2Impl = (PsiFileImpl)h2;
      assertNotNull(h2Impl.getStub());
      assertFalse(h2Impl.isContentsLoaded());

      WriteAction.run(() -> rootManager.setProjectSdk(sdk27));
      PsiFile f = myFixture.addFileToProject("sdk/a.erl", "-module(a).\n-include(\"h1.hrl\").\n-export([f/0]).\nf() -> ?B.\n");
      ErlangMacroLayer.Table t = inBackground(() -> ErlangMacroLayer.table((ErlangFile)f));
      assertNotNull(t);
    }
    finally {
      WriteAction.run(() -> rootManager.setProjectSdk(prevSdk));
    }
  }

  private void edit(PsiFile f, String text) {
    Document d = PsiDocumentManager.getInstance(getProject()).getDocument(f);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> d.insertString(d.getTextLength(), text));
    PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
  }
}
