package org.intellij.erlang.macrolayer;

import com.intellij.codeInsight.CodeInsightSettings;
import com.intellij.codeInsight.completion.CompletionType;
import com.intellij.codeInsight.lookup.LookupElement;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.testFramework.LightProjectDescriptor;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.*;

import static org.intellij.erlang.macrolayer.LayerTestSupport.*;

/**
 * Round 6 (next), item 2: completion of ordinary names after a fragment use in the same clause. The main tree's error
 * recovery after {@code foo?PAR} puts the rest of the clause into dummy blocks, so the providers find nothing there;
 * the layer runs them in the expanded copy. Each case is compared with its control: the same text with every macro use
 * replaced by its body (the text erlc compiles). The case must offer every item that the control offers for the prefix.
 */
public class ErlangMacroLayerCompletionTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private boolean myAutocomplete;
  private int myN;

  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return descriptor();
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    setUpProjectSdk();
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    ErlangMacroLayerLog.enableForTests(true);
    ErlangMacroLayerLog.reset();
    myAutocomplete = CodeInsightSettings.getInstance().AUTOCOMPLETE_ON_CODE_COMPLETION;
    CodeInsightSettings.getInstance().AUTOCOMPLETE_ON_CODE_COMPLETION = false;
    myFixture.addFileToProject("c/mylists.erl", "-module(mylists).\n-export([reverse/1, reverse/2, map/2]).\n" +
                                                "reverse(L) -> L.\nreverse(L, T) -> L ++ T.\nmap(F, L) -> [F(X) || X <- L].\n");
    myFixture.addFileToProject("c/h.hrl", "-define(HPAR, ()).\n");
  }

  @Override
  protected void tearDown() throws Exception {
    try {
      CodeInsightSettings.getInstance().AUTOCOMPLETE_ON_CODE_COMPLETION = myAutocomplete;
      ErlangMacroLayerLog.enableForTests(false);
    }
    finally {
      super.tearDown();
    }
  }

  /** The lookup strings offered at {@code <caret>}, after the file is highlighted (in tests completion runs on the UI thread). */
  private List<String> complete(String text) {
    int caret = text.indexOf("<caret>");
    assertTrue(caret >= 0);
    String body = text.replace("<caret>", "");
    String module = "m" + (myN++);
    body = body.replace("-module(m).", "-module(" + module + ").");
    PsiFile f = myFixture.addFileToProject("c/" + module + ".erl", body);
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    myFixture.doHighlighting();
    myFixture.getEditor().getCaretModel().moveToOffset(caret + ("-module(" + module + ").").length() - "-module(m).".length());
    LookupElement[] items = myFixture.complete(CompletionType.BASIC);
    List<String> r = new ArrayList<>();
    if (items != null) {
      for (LookupElement e : items) {
        r.add(e.getLookupString());
        PsiElement psi = e.getPsiElement();
        if (psi != null) {
          PsiFile pf = psi.getContainingFile();
          assertNull("a lookup element's target is in an expanded copy: " + e + " " + psi, pf == null ? null : pf.getUserData(ErlangMacroLayer.COPY_OF));
        }
      }
    }
    myFixture.getLookup();
    if (myFixture.getLookup() != null) myFixture.getLookup().hideLookup(true);
    return r;
  }

  private void check(String what, String withMacro, String control, String... expected) {
    int taken0 = takenOver();
    List<String> got = complete(withMacro);
    int taken = takenOver() - taken0;
    List<String> want = complete(control);
    System.out.println("LAYER-COMPLETION " + what + ": with the macro " + got + " (through the copy: " + taken + "); control " + want + " events " + ErlangMacroLayerLog.events().stream().filter(e -> e.kind().equals("COMPLETION")).map(e -> e.reason()).toList());
    for (String e : expected) assertTrue(what + ": the control offers " + e + ": " + want, want.contains(e));
    List<String> missing = new ArrayList<>(want);
    missing.removeAll(got);
    assertTrue(what + ": not offered with the macro: " + missing + "; offered " + got, missing.isEmpty());
  }

  /** Completions answered through the copy (by reflection, so that the test also runs on a build without the contributor). */
  private static int takenOver() {
    try {
      java.lang.reflect.Field f = Class.forName("org.intellij.erlang.macrolayer.ErlangMacroLayerCompletionContributor").getDeclaredField("TAKEN_OVER");
      f.setAccessible(true);
      return ((Number)f.get(null)).intValue();
    }
    catch (ReflectiveOperationException e) {
      return 0;
    }
  }

  private static final String HEAD = "-module(m).\n-export([f/2]).\n-define(PAR, ()).\n-define(ID(X), X).\n-define(SEP, ;).\n" +
                                     "-record(rec_one, {field_a, field_b}).\n-include(\"h.hrl\").\nfoo() -> ok.\nhello_world() -> ok.\n";

  public void testVariable() {
    check("variable", HEAD + "f(Abc1, Abc2) ->\n  foo?PAR,\n  X1 = Ab<caret>,\n  X1.\n",
          HEAD + "f(Abc1, Abc2) ->\n  foo(),\n  X1 = Ab<caret>,\n  X1.\n", "Abc1", "Abc2");
  }

  public void testLocalFunction() {
    check("local function", HEAD + "f(A, _) ->\n  foo?PAR,\n  X1 = hel<caret>,\n  {A, X1}.\n",
          HEAD + "f(A, _) ->\n  foo(),\n  X1 = hel<caret>,\n  {A, X1}.\n", "hello_world");
  }

  public void testRecordName() {
    check("record name", HEAD + "f(A, _) ->\n  foo?PAR,\n  X1 = #rec_<caret>,\n  {A, X1}.\n",
          HEAD + "f(A, _) ->\n  foo(),\n  X1 = #rec_<caret>,\n  {A, X1}.\n", "rec_one");
  }

  public void testRecordField() {
    check("record field", HEAD + "f(R, _) ->\n  foo?PAR,\n  X1 = R#rec_one{fie<caret>},\n  X1.\n",
          HEAD + "f(R, _) ->\n  foo(),\n  X1 = R#rec_one{fie<caret>},\n  X1.\n", "field_a", "field_b");
  }

  /** 3e (from the real IDE): a field access after a fragment use. */
  public void testRecordFieldAccess() {
    check("record field access", HEAD + "f(R, _) ->\n  foo?PAR,\n  X1 = R#rec_one.fie<caret>,\n  X1.\n",
          HEAD + "f(R, _) ->\n  foo(),\n  X1 = R#rec_one.fie<caret>,\n  X1.\n", "field_a", "field_b");
  }

  /** 3e: a record being typed, its brace not closed yet. */
  public void testRecordFieldInAnUnclosedRecord() {
    check("record field, brace not closed", HEAD + "f(_, _) ->\n  foo?PAR,\n  X1 = #rec_one{fie<caret>\n  X1.\n",
          HEAD + "f(_, _) ->\n  foo(),\n  X1 = #rec_one{fie<caret>\n  X1.\n", "field_a", "field_b");
    check("record update, brace not closed", HEAD + "f(R, _) ->\n  foo?PAR,\n  X1 = R#rec_one{fie<caret>\n  X1.\n",
          HEAD + "f(R, _) ->\n  foo(),\n  X1 = R#rec_one{fie<caret>\n  X1.\n", "field_a", "field_b");
  }

  public void testRemoteFunction() {
    check("module:function", HEAD + "f(L, _) ->\n  foo?PAR,\n  X1 = mylists:rev<caret>,\n  X1.\n",
          HEAD + "f(L, _) ->\n  foo(),\n  X1 = mylists:rev<caret>,\n  X1.\n", "reverse");
  }

  public void testAfterASeparatorMacroBetweenClauses() {
    check("after a separator macro", HEAD + "f(1, _) -> a ?SEP\nf(Abc1, Abc2) -> Ab<caret>.\n",
          HEAD + "f(1, _) -> a ;\nf(Abc1, Abc2) -> Ab<caret>.\n", "Abc1", "Abc2");
  }

  public void testInsideTheArgumentsOfAMacroUse() {
    check("inside the arguments of a macro use", HEAD + "f(Abc1, Abc2) ->\n  foo?PAR,\n  ?ID(Ab<caret>).\n",
          HEAD + "f(Abc1, Abc2) ->\n  foo(),\n  (Ab<caret>).\n", "Abc1", "Abc2");
  }

  public void testInAFormWithAHeaderMacro() {
    check("header macro", HEAD + "f(Abc1, Abc2) ->\n  foo?HPAR,\n  X1 = Ab<caret>,\n  X1.\n",
          HEAD + "f(Abc1, Abc2) ->\n  foo(),\n  X1 = Ab<caret>,\n  X1.\n", "Abc1", "Abc2");
  }

  /**
   * A query under the passive mark ({@code ErlangMacroLayer.asPassiveQuery}): right after a key press it builds
   * nothing; it waits for the copy, and the next key press makes it give up. (N1: the completion contributor no longer
   * puts this mark on the auto-popup; ErlangMacroLayerAutoPopupTest covers the auto-popup itself.)
   */
  public void testAutoPopupBuildsNothingWhileTyping() throws Exception {
    PsiFile f = myFixture.addFileToProject("c/auto.erl", HEAD.replace("-module(m).", "-module(auto).") +
                                                          "f(Abc1, Abc2) ->\n  foo?PAR,\n  X1 = Ab,\n  X1.\n");
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    myFixture.doHighlighting();
    int builds0 = builds().size();
    // "still typing" whatever the clock says: the popup waits until the next key press
    ErlangMacroLayer.setQuietMillisForTests(600_000, getTestRootDisposable());
    ErlangMacroLayer.setPassiveWaitMillisForTests(600_000, getTestRootDisposable());
    com.intellij.openapi.editor.Document d = com.intellij.psi.PsiDocumentManager.getInstance(getProject()).getDocument(f);
    for (int i = 0; i < 3; i++) {
      com.intellij.openapi.command.WriteCommandAction.runWriteCommandAction(getProject(), () -> d.insertString(d.getTextLength(), "%"));
      com.intellij.psi.PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
      java.util.concurrent.Future<Object> popup = com.intellij.openapi.application.ApplicationManager.getApplication().executeOnPooledThread(
        () -> inBackgroundWithIndicator(() -> ErlangMacroLayer.asPassiveQuery(() -> ErlangMacroLayer.getCopy(f, "completion"))));
      Thread.sleep(100);
      assertFalse("the auto-popup waits", popup.isDone());
      com.intellij.openapi.command.WriteCommandAction.runWriteCommandAction(getProject(), () -> d.insertString(d.getTextLength(), "%"));
      assertNull("the next key press: master's answer", popup.get(30, java.util.concurrent.TimeUnit.SECONDS));
      com.intellij.psi.PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
    }
    assertEquals("no build while typing", builds0, builds().size());
    assertEquals(0, count("CANCELLED"));
  }

  /** The cost of the extra parse in a large file (about 200 KB), printed; the result must still be right. */
  public void testCostInALargeFile() {
    StringBuilder big = new StringBuilder(HEAD);
    for (int i = 0; i < 2000; i++) big.append("g").append(i).append("(X) ->\n  case X of\n    {a, Y} -> Y + ").append(i).append(";\n    _ -> [X, X]\n  end.\n");
    String withMacro = big + "f(Abc1, Abc2) ->\n  foo?PAR,\n  X1 = Ab<caret>,\n  X1.\n";
    long t0 = System.nanoTime();
    List<String> got = complete(withMacro);
    long ms = (System.nanoTime() - t0) / 1_000_000;
    System.out.println("LAYER-COMPLETION large file: " + withMacro.length() + " chars, parse of the copy's text with the dummy " +
                       ErlangMacroLayerCompletionContributor.ourLastParseNanos / 1_000_000 + " ms, highlighting and completion " + ms + " ms");
    assertTrue(got.toString(), got.containsAll(List.of("Abc1", "Abc2")));
  }

  // ------------------------------------------------------------------------------------------------ item 3

  private static final String MADE = "-module(m).\n-export([f/1, g/1]).\n-define(DEF(N), N() -> ok).\n-define(BIND(V), V = 1).\n" +
                                     "-define(HX, Xh = 5).\n-define(R, -record(mr, {mf1, mf2})).\n?DEF(zqhello).\n?R.\n";
  /** The same names written out, as erlc sees them. */
  private static final String WRITTEN = "-module(m).\n-export([f/1, g/1]).\nzqhello() -> ok.\n-record(mr, {mf1, mf2}).\n";

  public void testFunctionMadeByAMacro() {
    check("function made by ?DEF", MADE + "g(_) -> zqh<caret>.\nf(_) -> ok.\n", WRITTEN + "g(_) -> zqh<caret>.\nf(_) -> ok.\n", "zqhello");
  }

  public void testExportOfAFunctionMadeByAMacro() {
    check("export of a function made by ?DEF", MADE + "-export([zqh<caret>]).\ng(_) -> ok.\nf(_) -> ok.\n",
          WRITTEN + "-export([zqh<caret>]).\ng(_) -> ok.\nf(_) -> ok.\n", "zqhello");
  }

  public void testVariableBoundThroughAMacroArgument() {
    check("variable bound by ?BIND(Xyz)", MADE + "f(_) -> ?BIND(Xyz), Xy<caret>.\ng(_) -> ok.\n",
          WRITTEN + "f(_) -> Xyz = 1, Xy<caret>.\ng(_) -> ok.\n", "Xyz");
  }

  public void testFreeVariableOfAMacroBody() {
    check("free variable of ?HX", MADE + "f(_) -> ?HX, X<caret>.\ng(_) -> ok.\n",
          WRITTEN + "f(_) -> Xh = 5, X<caret>.\ng(_) -> ok.\n", "Xh");
  }

  public void testRecordMadeByAMacro() {
    check("record made by ?R", MADE + "f(_) -> #m<caret>.\ng(_) -> ok.\n", WRITTEN + "f(_) -> #m<caret>.\ng(_) -> ok.\n", "mr");
  }

  public void testFieldOfARecordMadeByAMacro() {
    check("field of a record made by ?R", MADE + "f(X) -> X#mr{m<caret>}.\ng(_) -> ok.\n",
          WRITTEN + "f(X) -> X#mr{m<caret>}.\ng(_) -> ok.\n", "mf1", "mf2");
  }

  /** The items offered at {@code <caret>} for a lookup string, in order, each as the text of its target's line (or null). */
  private List<String> targets(String text, String lookup) {
    complete(text);
    myFixture.complete(CompletionType.BASIC);
    LookupElement[] items = myFixture.getLookupElements();
    assertNotNull(items);
    String fileText = myFixture.getFile().getText();
    List<String> r = new ArrayList<>();
    for (LookupElement e : items) {
      if (!e.getLookupString().equals(lookup)) continue;
      PsiElement psi = e.getPsiElement();
      if (psi == null) { r.add(null); continue; }
      int at = psi.getTextRange().getStartOffset();
      int start = fileText.lastIndexOf('\n', at - 1) + 1;
      int end = fileText.indexOf('\n', at);
      r.add(fileText.substring(start, end < 0 ? fileText.length() : end));
    }
    if (myFixture.getLookup() != null) myFixture.getLookup().hideLookup(true);
    return r;
  }

  // Issue 2023 review: the parameters of a source type come from a macro, so the copy counts another arity
  public void testSourceTypeWithMacroParametersKeepsItsTarget() {
    List<String> got = targets("-module(m).\n-export_type([zq_t/2, zq_u/0]).\n-define(PAR, ()).\n-define(ARGS, A, B).\n" +
                               "-type zq_t(?ARGS) :: {?ARGS}.\n-type zq_u() :: [].\n-spec f?PAR -> zq_<caret>.\nf() -> ok.\n", "zq_t");
    assertEquals(List.of("-type zq_t(?ARGS) :: {?ARGS}."), got);
  }

  // Issue 2023: a type made by a macro beside a source type of the same name and another arity
  public void testMadeTypeBesideSourceTypeOfOtherArity() {
    List<String> got = targets("-module(m).\n-export_type([zq_t/0, zq_t/1]).\n-define(PAR, ()).\n-define(T(N), -type N() :: []).\n" +
                               "?T(zq_t).\n-type zq_t(X) :: [X].\n-spec f?PAR -> zq_<caret>.\nf() -> ok.\n", "zq_t");
    Collections.sort(got);
    assertEquals(List.of("-type zq_t(X) :: [X].", "?T(zq_t)."), got);
  }

  /** The names are kept on the file (strings only) for the auto-popup, which uses them when the copy is one edit old. */
  public void testMadeNamesAreKeptOnTheFile() {
    complete(MADE + "g(_) -> zqh<caret>.\nf(_) -> ok.\n");
    PsiFile f = myFixture.getFile();
    ErlangMacroLayerCompletionContributor.Made made = f.getUserData(ErlangMacroLayerCompletionContributor.MADE_NAMES);
    assertNotNull(made);
    assertEquals(Set.of("zqhello/0"), made.functions().keySet());
    assertEquals(Set.of("mr"), made.records().keySet());
    assertEquals(List.of("mf1", "mf2"), made.fields().get("mr"));
    assertTrue("no target is kept", made.functions().values().stream().allMatch(Objects::isNull));
  }

  /**
   * 3d: time to the main tree's items and to the end, after a fragment use (the copy's items come last) and in an
   * ordinary function of the same file (no copy parsed), with the layer on and off (master's completion), in a file
   * of about 140 KB; 5 completions each, after one warm-up. Printed; the ordinary function must not take over.
   */
  public void testTimeToTheItems() {
    StringBuilder big = new StringBuilder(HEAD);
    for (int i = 0; i < 2000; i++) big.append("g").append(i).append("(X) ->\n  case X of\n    {a, Y} -> Y + ").append(i).append(";\n    _ -> [X, X]\n  end.\n");
    String fragment = big + "f(Abc1, Abc2) ->\n  foo?PAR,\n  X1 = Ab<caret>,\n  X1.\nh(Abc3, Abc4) -> {Abc3, Abc4}.\n";
    String ordinary = big + "f(Abc1, Abc2) ->\n  foo?PAR,\n  X1 = Abc1,\n  X1.\nh(Abc3, Abc4) -> Ab<caret>.\n";
    for (String mode : List.of("layer", "off")) {
      com.intellij.openapi.Disposable d = com.intellij.openapi.util.Disposer.newDisposable();
      ErlangMacroLayer.setModeForTests("off".equals(mode) ? ErlangMacroLayer.Mode.OFF : ErlangMacroLayer.Mode.LAYER, d);
      for (String[] c : new String[][]{{"after a fragment", fragment}, {"ordinary function", ordinary}}) {
        List<Long> total = new ArrayList<>(), main = new ArrayList<>(), all = new ArrayList<>();
        int taken0 = takenOver();
        List<String> got = null;
        for (int i = 0; i < 6; i++) {
          ErlangMacroLayerCompletionContributor.ourLastMainNanos = 0;
          ErlangMacroLayerCompletionContributor.ourLastTotalNanos = 0;
          String text = c[1];
          int caret = text.indexOf("<caret>");
          String module = "t" + (myN++);
          PsiFile f = myFixture.addFileToProject("c/" + module + ".erl", text.replace("<caret>", "").replace("-module(m).", "-module(" + module + ")."));
          myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
          myFixture.doHighlighting();
          myFixture.getEditor().getCaretModel().moveToOffset(caret + module.length() - 1);
          long t0 = System.nanoTime();
          LookupElement[] items = myFixture.complete(CompletionType.BASIC);
          long t = System.nanoTime() - t0;
          if (myFixture.getLookup() != null) myFixture.getLookup().hideLookup(true);
          if (i == 0) continue;
          total.add(t / 1_000_000);
          main.add(ErlangMacroLayerCompletionContributor.ourLastMainNanos / 1_000_000);
          all.add(ErlangMacroLayerCompletionContributor.ourLastTotalNanos / 1_000_000);
          got = new ArrayList<>();
          if (items != null) for (LookupElement e : items) if (e.getLookupString().startsWith("Ab")) got.add(e.getLookupString());
        }
        Collections.sort(total);
        System.out.println("LAYER-COMPLETION-TIME mode=" + mode + " " + c[0] + ": completion ms " + total + ", contributor to main items ms " + main +
                           ", contributor to end ms " + all + ", through the copy " + (takenOver() - taken0) + ", items " + got);
        if (c[0].startsWith("ordinary")) assertEquals("no copy in an ordinary function", taken0, takenOver());
      }
      com.intellij.openapi.util.Disposer.dispose(d);
    }
  }

  /** A form that the main tree parses: the layer does not take part, and completion is master's. */
  public void testAFormTheMainTreeParsesIsLeftToMaster() {
    int taken0 = takenOver();
    List<String> got = complete(HEAD + "f(Abc1, Abc2) ->\n  X1 = ?ID(Abc1),\n  Ab<caret>.\n");
    assertTrue(got.toString(), got.containsAll(List.of("Abc1", "Abc2")));
    assertEquals(taken0, takenOver());
  }

  /**
   * #1486: after {@code setup?PAR,} the recovery makes {@code hello().} a function, and {@code ?DEF(hello).} makes
   * hello/0: it is offered once.
   */
  public void testFunctionMadeByMacroAndByRecoveryIsOfferedOnce() throws Exception {
    String greet = read(java.nio.file.Paths.get("testData/macroLayer/nav", "greet.erl")).replace("-module(greet).", "-module(m).");
    List<String> got = complete(greet.replace("io:format(\"ready~n\").", "hel<caret>,\n  io:format(\"ready~n\")."));
    assertEquals(got.toString(), 1, Collections.frequency(got, "hello"));
  }

  /** #1486: another module that exports hello/0 does not hide the hello/0 that ?DEF(hello). makes here. */
  public void testFunctionMadeByMacroIsOfferedWhenAnotherModuleExportsItToo() {
    myFixture.addFileToProject("c/other.erl", "-module(other).\n-export([hello/0]).\nhello() -> ok.\n");
    List<String> got = complete("-module(m).\n-export([start/0, hello/0]).\n-define(DEF(Name), Name() -> ok).\n" +
                                "start() ->\n  hel<caret>,\n  ok.\n?DEF(hello).\n");
    assertTrue(got.toString(), got.containsAll(List.of("hello", "other:hello")));
  }

  /** #1538: after {@code ssl_manager:} only the exports of ssl_manager are offered, not the functions ?TEST makes here. */
  public void testFunctionMadeByMacroIsNotOfferedAfterAnotherModule() {
    myFixture.addFileToProject("c/ssl_manager.erl", "-module(ssl_manager).\n-export([start_link/1, cache/0]).\n" +
                                                    "start_link(_) -> ok.\ncache() -> ok.\n");
    List<String> got = complete("-module(m).\n-export([all/0, small_order/0, big_order/0]).\n\n" +
                                "-define(TEST(Name, Expr), Name() -> Expr).\n\n" +
                                "?TEST(small_order, ok = orders:check(5)).\n?TEST(big_order, too_big = orders:check(500)).\n\n" +
                                "all() ->\n  small_order(),\n  big_order(),\n  ssl_manager:<caret>.\n");
    assertTrue(got.toString(), got.containsAll(List.of("cache", "start_link")));
    assertFalse(got.toString(), got.contains("small_order") || got.contains("big_order"));
  }

  /** #1909: after {@code fun ssl_manager:} only the exports of ssl_manager are offered, not the functions ?TEST makes here. */
  public void testFunctionMadeByMacroIsNotOfferedAfterFunOfAnotherModule() {
    myFixture.addFileToProject("c/ssl_manager.erl", "-module(ssl_manager).\n-export([start_link/1, cache/0]).\n" +
                                                    "start_link(_) -> ok.\ncache() -> ok.\n");
    List<String> got = complete("-module(m).\n-export([all/0, small_order/0]).\n\n" +
                                "-define(TEST(Name, Expr), Name() -> Expr).\n\n" +
                                "?TEST(small_order, ok).\n\n" +
                                "all() ->\n  small_order(),\n  fun ssl_manager:s<caret>.\n");
    assertTrue(got.toString(), got.contains("start_link"));
    assertFalse(got.toString(), got.contains("small_order"));
  }

  /** #1909: with a fragment macro in the clause, the made functions are still not offered after {@code fun} of another module. */
  public void testFunctionMadeByMacroIsNotOfferedAfterFunOfAnotherModuleWithFragmentMacro() {
    myFixture.addFileToProject("c/ssl_manager.erl", "-module(ssl_manager).\n-export([start_link/1, cache/0]).\n" +
                                                    "start_link(_) -> ok.\ncache() -> ok.\n");
    List<String> got = complete("-module(m).\n-export([all/0, small_order/0]).\n\n" +
                                "-define(PAR, ()).\n-define(TEST(Name, Expr), Name() -> Expr).\n\n" +
                                "?TEST(small_order, ok).\n\nlocal_fn() -> ok.\n\n" +
                                "all() ->\n  local_fn?PAR,\n  fun ssl_manager:s<caret>.\n");
    assertFalse(got.toString(), got.contains("small_order"));
  }

  /** #1909: after {@code fun} and the file's own module name the functions ?TEST makes there are offered, but only the exported ones. */
  public void testExportedFunctionMadeByMacroIsOfferedAfterFunOfTheOwnModule() {
    String text = "-module(shop).\n-export([all/0, small_order/0, small_fn/0]).\n\n" +
                  "-define(TEST(Name, Expr), Name() -> Expr).\n\n" +
                  "?TEST(small_order, ok).\n?TEST(small_hidden, ok).\n\nsmall_fn() -> ok.\n\n" +
                  "all() ->\n  small_hidden(),\n  fun shop:s<caret>.\n";
    PsiFile f = myFixture.addFileToProject("c/shop.erl", text.replace("<caret>", ""));
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    myFixture.doHighlighting();
    myFixture.getEditor().getCaretModel().moveToOffset(text.indexOf("<caret>"));
    myFixture.complete(CompletionType.BASIC);
    List<String> got = myFixture.getLookupElementStrings();
    assertNotNull(got);
    assertTrue(got.toString(), got.contains("small_order"));
    assertFalse(got.toString(), got.contains("small_hidden"));
  }

  /** #1909: with a fragment macro in the clause, after {@code fun} and the own module name the exported made functions are offered. */
  public void testExportedFunctionMadeByMacroIsOfferedAfterFunOfTheOwnModuleWithFragmentMacro() {
    String text = "-module(shop).\n-export([all/0, small_order/0, small_fn/0]).\n\n" +
                  "-define(PAR, ()).\n-define(TEST(Name, Expr), Name() -> Expr).\n\n" +
                  "?TEST(small_order, ok).\n?TEST(small_hidden, ok).\n\nlocal_fn() -> ok.\nsmall_fn() -> ok.\n\n" +
                  "all() ->\n  small_hidden(),\n  local_fn?PAR,\n  fun shop:s<caret>.\n";
    PsiFile f = myFixture.addFileToProject("c/shop.erl", text.replace("<caret>", ""));
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    myFixture.doHighlighting();
    myFixture.getEditor().getCaretModel().moveToOffset(text.indexOf("<caret>"));
    myFixture.complete(CompletionType.BASIC);
    List<String> got = myFixture.getLookupElementStrings();
    assertNotNull(got);
    assertTrue(got.toString(), got.contains("small_order"));
    assertFalse(got.toString(), got.contains("small_hidden"));
  }

  /** #1538: after the file's own module name the functions ?TEST makes there are offered, but only the exported ones. */
  public void testExportedFunctionMadeByMacroIsOfferedAfterTheOwnModule() {
    String text = "-module(shop).\n-export([all/0, small_order/0]).\n\n" +
                  "-define(TEST(Name, Expr), Name() -> Expr).\n\n" +
                  "?TEST(small_order, ok).\n?TEST(hidden_order, ok).\n\n" +
                  "all() ->\n  hidden_order(),\n  shop:<caret>.\n";
    PsiFile f = myFixture.addFileToProject("c/shop.erl", text.replace("<caret>", ""));
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    myFixture.doHighlighting();
    myFixture.getEditor().getCaretModel().moveToOffset(text.indexOf("<caret>"));
    myFixture.complete(CompletionType.BASIC);
    List<String> got = myFixture.getLookupElementStrings();
    assertNotNull(got);
    assertTrue(got.toString(), got.contains("small_order"));
    assertFalse(got.toString(), got.contains("hidden_order"));
  }

  /** #1857: after the own module name the exported functions ?TEST makes are offered also when the clause uses a fragment macro. */
  public void testExportedFunctionMadeByMacroIsOfferedAfterTheOwnModuleWithFragmentMacro() {
    String text = "-module(shop).\n-export([all/0, small_order/0]).\n\n" +
                  "-define(PAR, ()).\n-define(TEST(Name, Expr), Name() -> Expr).\n\n" +
                  "?TEST(small_order, ok).\n?TEST(hidden_order, ok).\n\nlocal_fn() -> ok.\n\n" +
                  "all() ->\n  hidden_order(),\n  local_fn?PAR,\n  shop:<caret>.\n";
    PsiFile f = myFixture.addFileToProject("c/shop.erl", text.replace("<caret>", ""));
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    myFixture.doHighlighting();
    myFixture.getEditor().getCaretModel().moveToOffset(text.indexOf("<caret>"));
    myFixture.complete(CompletionType.BASIC);
    List<String> got = myFixture.getLookupElementStrings();
    assertNotNull(got);
    assertTrue(got.toString(), got.contains("all"));
    assertTrue(got.toString(), got.contains("small_order"));
    assertFalse(got.toString(), got.contains("hidden_order"));
  }

  /** #1857: with a fragment macro in the clause, the made functions are still not offered after another module. */
  public void testFunctionMadeByMacroIsNotOfferedAfterAnotherModuleWithFragmentMacro() {
    myFixture.addFileToProject("c/ssl_manager.erl", "-module(ssl_manager).\n-export([start_link/1, cache/0]).\n" +
                                                    "start_link(_) -> ok.\ncache() -> ok.\n");
    List<String> got = complete("-module(m).\n-export([all/0, small_order/0]).\n\n" +
                                "-define(PAR, ()).\n-define(TEST(Name, Expr), Name() -> Expr).\n\n" +
                                "?TEST(small_order, ok).\n\nlocal_fn() -> ok.\n\n" +
                                "all() ->\n  local_fn?PAR,\n  ssl_manager:<caret>.\n");
    assertTrue(got.toString(), got.containsAll(List.of("cache", "start_link")));
    assertFalse(got.toString(), got.contains("small_order"));
  }

  /** #1857: with a fragment macro and a prefix after the own module name, the exported made function is offered once. */
  public void testExportedFunctionMadeByMacroIsOfferedOnceAfterTheOwnModuleWithFragmentMacroAndPrefix() {
    String text = "-module(shop).\n-export([all/0, small_order/0, small_fn/0]).\n\n" +
                  "-define(PAR, ()).\n-define(TEST(Name, Expr), Name() -> Expr).\n\n" +
                  "?TEST(small_order, ok).\n\nsmall_fn() -> ok.\n\n" +
                  "all() ->\n  small_fn?PAR,\n  shop:sm<caret>.\n";
    PsiFile f = myFixture.addFileToProject("c/shop.erl", text.replace("<caret>", ""));
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    myFixture.doHighlighting();
    myFixture.getEditor().getCaretModel().moveToOffset(text.indexOf("<caret>"));
    myFixture.complete(CompletionType.BASIC);
    List<String> got = myFixture.getLookupElementStrings();
    assertNotNull(got);
    assertEquals(got.toString(), List.of("small_fn", "small_order"), got.stream().sorted().toList());
  }

  /** #1850: after ?MODULE the functions ?TEST makes in the file are offered as after its own name, only the exported ones, once. */
  public void testExportedFunctionMadeByMacroIsOfferedAfterModuleMacro() {
    String text = "-module(shop).\n-export([all/0, small_order/0]).\n\n" +
                  "-define(TEST(Name, Expr), Name() -> Expr).\n\n" +
                  "?TEST(small_order, ok).\n?TEST(hidden_order, ok).\n\n" +
                  "all() ->\n  hidden_order(),\n  ?MODULE:<caret>.\n";
    PsiFile f = myFixture.addFileToProject("c/shop.erl", text.replace("<caret>", ""));
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    myFixture.doHighlighting();
    myFixture.getEditor().getCaretModel().moveToOffset(text.indexOf("<caret>"));
    myFixture.complete(CompletionType.BASIC);
    List<String> got = myFixture.getLookupElementStrings();
    assertNotNull(got);
    assertEquals(got.toString(), 1, Collections.frequency(got, "small_order"));
    assertTrue(got.toString(), got.contains("all"));
    assertFalse(got.toString(), got.contains("hidden_order"));
  }

  /** #1538: after a variable qualifier the file's functions are offered, and the functions ?TEST makes there with them. */
  public void testFunctionMadeByMacroIsOfferedAfterAVariableQualifier() {
    List<String> got = complete("-module(m).\n-export([all/0, small_order/0]).\n\n" +
                                "-define(TEST(Name, Expr), Name() -> Expr).\n\n" +
                                "?TEST(small_order, ok).\nlocal_fn() -> ok.\n\n" +
                                "all() ->\n  local_fn(),\n  Mod = m,\n  Mod:<caret>.\n");
    assertTrue(got.toString(), got.containsAll(List.of("local_fn", "small_order")));
  }

  /** #1856: after a variable qualifier and a prefix that only the made function matches, the made function is offered. */
  public void testFunctionMadeByMacroIsOfferedAfterAVariableQualifierWithAPrefix() {
    List<String> got = complete("-module(m).\n-export([all/0, small_order/0]).\n\n" +
                                "-define(TEST(Name, Expr), Name() -> Expr).\n\n" +
                                "?TEST(small_order, ok).\nlocal_fn() -> ok.\n\n" +
                                "all() ->\n  local_fn(),\n  Mod = m,\n  Mod:sma<caret>.\n");
    assertTrue(got.toString(), got.contains("small_order"));
  }

  /** #1856: after a qualifier that is another expression and a prefix that only the made function matches, it is offered once. */
  public void testFunctionMadeByMacroIsOfferedAfterAnExpressionQualifierWithAPrefix() {
    List<String> got = complete("-module(m).\n-export([all/0, small_order/0]).\n\n" +
                                "-define(TEST(Name, Expr), Name() -> Expr).\n\n" +
                                "?TEST(small_order, ok).\nlocal_fn() -> m.\n\n" +
                                "all() ->\n  (local_fn()):sma<caret>.\n");
    assertEquals(got.toString(), 1, Collections.frequency(got, "small_order"));
  }

  /** #1537: after {@code ssl_manager:} the functions of ssl_manager are offered, not the small_order/0 that ?DEF makes here. */
  public void testFunctionMadeByMacroIsNotOfferedAfterAnotherModuleWithAPrefix() {
    myFixture.addFileToProject("c/ssl_manager.erl", "-module(ssl_manager).\n-export([start_link/1]).\nstart_link(_) -> ok.\n");
    List<String> got = complete("-module(m).\n-export([start/0, small_order/0]).\n-define(DEF(Name), Name() -> ok).\n" +
                                "?DEF(small_order).\nstart() ->\n  ssl_manager:s<caret>,\n  ok.\n");
    assertTrue(got.toString(), got.contains("start_link"));
    assertFalse(got.toString(), got.contains("small_order"));
  }

  /** #1537: in the import list of ssl_manager its functions are offered, not the small_order/0 that ?DEF makes here (erlc rejects importing it). */
  public void testFunctionMadeByMacroIsNotOfferedInAnImportList() {
    myFixture.addFileToProject("c/ssl_manager.erl", "-module(ssl_manager).\n-export([start_link/1]).\nstart_link(_) -> ok.\n");
    List<String> got = complete("-module(m).\n-export([start/0, small_order/0]).\n-import(ssl_manager, [s<caret>]).\n" +
                                "-define(DEF(Name), Name() -> ok).\n?DEF(small_order).\nstart() -> ok.\n");
    assertTrue(got.toString(), got.contains("start_link"));
    assertFalse(got.toString(), got.contains("small_order"));
  }


  /** The caret right after the closing parenthesis of a macro use: its place in the copy is right after the expansion. */
  public void testAfterTheClosingParenthesisOfAMacroUse() {
    int taken0 = takenOver();
    List<String> got = complete(HEAD + "f(Abc1, Abc2) ->\n  foo?PAR,\n  X1 = ?ID(Abc1)<caret>,\n  X1.\n");
    assertTrue(got.toString(), got.containsAll(List.of("Abc1", "Abc2")));
    assertEquals("through the copy", taken0 + 1, takenOver());
  }

  /** A variable that a macro binds, in a form with a syntax error after the caret: the main tree's position is whole. */
  public void testVariableBoundThroughAMacroWithASyntaxErrorAfterTheCaret() {
    check("variable bound by ?BIND(Xyz), error after the caret", MADE + "f(_) -> ?BIND(Xyz), Xy<caret>, ).\ng(_) -> ok.\n",
          WRITTEN + "f(_) -> Xyz = 1, Xy<caret>, ).\ng(_) -> ok.\n", "Xyz");
  }

  /** A type in a spec that the main tree loses: the file's type and the type a macro makes, with their real targets. */
  public void testTypeInASpecWithAMacro() {
    String head = "-module(m).\n-export([f/0]).\n-define(PAR, ()).\n-define(T(N), -type N() :: integer()).\n-type zq_own() :: atom().\n";
    check("type in a spec", head + "?T(zq_made).\n-spec f?PAR -> zq_<caret>.\nf() -> ok.\n",
          head + "-type zq_made() :: integer().\n-spec f() -> zq_<caret>.\nf() -> ok.\n", "zq_own", "zq_made");
    String text = head + "?T(zq_made).\n-spec f?PAR -> zq_<caret>.\nf() -> ok.\n";
    PsiFile f = myFixture.addFileToProject("c/types.erl", text.replace("<caret>", "").replace("-module(m).", "-module(types)."));
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    myFixture.doHighlighting();
    myFixture.getEditor().getCaretModel().moveToOffset(text.indexOf("<caret>") + "types".length() - 1);
    Map<String, PsiElement> targets = new HashMap<>();
    for (LookupElement e : myFixture.complete(CompletionType.BASIC)) targets.put(e.getLookupString(), e.getPsiElement());
    PsiElement own = targets.get("zq_own"), made = targets.get("zq_made");
    assertTrue(String.valueOf(own), own instanceof org.intellij.erlang.psi.ErlangTypeDefinition);
    assertEquals("-type zq_own() :: atom().", own.getText());
    assertSame(f, own.getContainingFile());
    assertNotNull(made);
    assertEquals("the name in ?T(zq_made)", "zq_made", made.getText());
    assertSame(f, made.getContainingFile());
    assertEquals(text.indexOf("?T(zq_made)") + "types".length() - 1 + 3, made.getTextRange().getStartOffset());
  }

  /** The fields of records that macros make, with a default, a type, none, and a record without fields. */
  public void testFieldsOfRecordsMadeByAMacro() {
    String head = "-module(m).\n-export([f/1]).\n";
    check("fields of ?R2", head + "-define(R2, -record(mr2, {a1 = 1, a2 :: integer(), a3})).\n-define(R3, -record(mr3, {})).\n" +
                           "?R2.\n?R3.\nf(X) -> X#mr2{a<caret>}.\n",
          head + "-record(mr2, {a1 = 1, a2 :: integer(), a3}).\n-record(mr3, {}).\nf(X) -> X#mr2{a<caret>}.\n", "a1", "a2", "a3");
    complete(head + "-define(R2, -record(mr2, {a1 = 1, a2 :: integer(), a3})).\n-define(R3, -record(mr3, {})).\n" +
             "?R2.\n?R3.\nf(X) -> X#mr2{a<caret>}.\n");
    ErlangMacroLayerCompletionContributor.Made made = myFixture.getFile().getUserData(ErlangMacroLayerCompletionContributor.MADE_NAMES);
    assertNotNull(made);
    assertEquals(Set.of("mr2", "mr3"), made.records().keySet());
    assertEquals(List.of("a1", "a2", "a3"), made.fields().get("mr2"));
    assertEquals(List.of(), made.fields().get("mr3"));
  }

  /**
   * A completion that replaces a selection: the platform's copy is not the real text with an insertion at the caret, so
   * the layer does not parse its copy and leaves the completion to the main tree. A selection shorter and longer than
   * the dummy identifier.
   */
  public void testCompletionThatReplacesASelectionIsLeftToTheMainTree() {
    for (String selected : List.of("xyz", "xyzxyzxyzxyzxyzxyzxyzxyz")) {
      String text = HEAD + "f(Abc1, Abc2) ->\n  foo?PAR,\n  X1 = Ab" + selected + ",\n  X1.\n";
      String module = "sel" + (myN++);
      PsiFile f = myFixture.addFileToProject("c/" + module + ".erl", text.replace("-module(m).", "-module(" + module + ")."));
      myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
      myFixture.doHighlighting();
      int start = text.indexOf("Ab" + selected) + 2 + module.length() - 1;
      myFixture.getEditor().getCaretModel().moveToOffset(start + selected.length());
      myFixture.getEditor().getCaretModel().getPrimaryCaret().setSelection(start, start + selected.length());
      ErlangMacroLayerLog.reset();
      int taken0 = takenOver();
      myFixture.complete(CompletionType.BASIC);
      if (myFixture.getLookup() != null) myFixture.getLookup().hideLookup(true);
      assertEquals(selected, taken0, takenOver());
      assertEquals(selected, List.of("skip:no-dummy"), ErlangMacroLayerLog.events().stream()
        .filter(e -> e.kind().equals("COMPLETION")).map(ErlangMacroLayerLog.Event::reason).toList());
    }
  }
}
