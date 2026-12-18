package org.intellij.erlang.macrolayer;

import com.intellij.codeInsight.daemon.impl.HighlightInfo;
import com.intellij.lang.annotation.HighlightSeverity;
import com.intellij.psi.PsiErrorElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.testFramework.LightProjectDescriptor;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.ArrayList;
import java.util.List;

import static org.intellij.erlang.macrolayer.LayerTestSupport.descriptor;

/**
 * Round 6: a macro use whose expansion erlc rejects is an error on the use. The expected errors are erlc's (OTP 29.1):
 * each file marked here with an error fails with "syntax error before: X" on that line; each file without an error
 * compiles.
 */
public class ErlangMacroLayerExpansionErrorTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return descriptor();
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    setUpProjectSdk();
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    // the fixture runs the external annotator on the UI thread
    ErlangMacroLayer.setEdtBuildForTests(true, getTestRootDisposable());
  }

  private void doTest(String text) {
    myFixture.configureByText("main.erl", text);
    myFixture.checkHighlighting(false, false, false);
  }

  private static String err(String macro, String before, String use) {
    return "<error descr=\"The expansion of ?" + macro + " is not valid Erlang: syntax error before: " + before + "\">" + use + "</error>";
  }

  /** The owner's file. erlc: main.erl:8:4: syntax error before: ')'. */
  public void testOwnerFile() {
    doTest("""
             -module(main).
             -author("ignatov").

             %% API
             -export([main/0]).

             -define(PAR, ()).

             main() ->
               foo(),
               %s,

               io:format("hello").

             foo() ->
               ok.
             """.formatted(err("PAR", "')'", "?PAR")));
  }

  /** The owner's first file compiles: no error. */
  public void testValidFragmentUseHasNoError() {
    doTest(ErlangMacroUseTest.OWNER);
  }

  /** The same macro is fine in one function and broken in another: the error is on the broken use only. */
  public void testSameMacroValidElsewhere() {
    doTest("-module(main).\n-export([a/0, b/0]).\n-define(PAR, ()).\na() -> foo?PAR.\nb() -> " + err("PAR", "')'", "?PAR") +
           ", ok.\nfoo() -> ok.\n");
  }

  /**
   * One form, two uses of the same macro: one valid, one broken. The valid one is a fragment, a syntax error of the main
   * tree; the expansion error replaces it.
   */
  public void testTwoUsesInOneFormOneBroken() {
    doTest("-module(main).\n-export([a/0]).\n-define(PAR, ()).\na() -> foo?PAR, " + err("PAR", "')'", "?PAR") + ", ok.\nfoo() -> ok.\n");
  }

  /** A plain macro and a broken one in the same form. */
  public void testPlainAndBrokenInOneForm() {
    doTest("-module(main).\n-export([a/0]).\n-define(N, 42).\n-define(PAR, ()).\na() -> X = ?N, " + err("PAR", "')'", "?PAR") + ", X.\n");
  }

  /** A macro of a header: the error is on the use in the file, the header has none. */
  public void testHeaderMacro() {
    myFixture.addFileToProject("h.hrl", "-define(HPAR, ()).\n");
    doTest("-module(main).\n-include(\"h.hrl\").\n-export([a/0]).\na() -> " + err("HPAR", "')'", "?HPAR") + ", ok.\n");
  }

  /**
   * The broken token comes from an argument: the error is on that token. erlc: syntax error before: 1. (With the plain
   * body {@code fun N/0} alone the use would need no copy, and the layer would not see it: see the report.)
   */
  public void testBrokenByArgument() {
    doTest("-module(main).\n-export([a/0]).\n-define(F(N), ok, fun N/0).\na() -> ?F(" + err("F", "1", "1") + ").\n");
  }

  /** Two uses of a macro with arguments in one form: the arguments make one valid and one broken. */
  public void testTwoUsesOfAnArgumentMacro() {
    doTest("-module(main).\n-export([a/0]).\n-define(F(N), ok, fun N/0).\na() -> ?F(a), ?F(" + err("F", "1", "1") + ").\n");
  }

  /**
   * A plain macro (its body alone is an expression) with an argument that breaks it: the main highlighting never sends
   * such a form to the copy; the separate pass checks it when erlang.macro.layer.red.plain is on (off by default).
   * erlc: syntax error before: 1.
   */
  public void testPlainMacroBrokenByArgument() {
    ErlangMacroLayerExpansionErrors.setChecksPlainFormsForTests(true, getTestRootDisposable());
    doTest("-module(main).\n-export([a/0]).\n-define(F(N), fun N/0).\na() -> ?F(" + err("F", "1", "1") + ").\n");
  }

  /** The same with the check of plain forms off (the default): nothing. */
  public void testPlainMacroBrokenByArgumentWithPlainCheckOff() {
    ErlangMacroLayerExpansionErrors.setChecksPlainFormsForTests(false, getTestRootDisposable());
    doTest("-module(main).\n-export([a/0]).\n-define(F(N), fun N/0).\na() -> ?F(1).\n");
  }

  /**
   * A raw body (the parser cannot read {@code #r.N} as an expression) without the tokens of the parser's known gaps:
   * checked too. erlc: syntax error before: 1.
   */
  public void testRawBodyWithoutKnownGapsIsChecked() {
    doTest("-module(main).\n-export([a/1]).\n-record(r, {f}).\n-define(PAIRF(N), #r.N, N).\na(X) -> {X, ?PAIRF(" + err("PAIRF", "1", "1") + ")}.\n");
  }

  /**
   * Not shown, on purpose: a raw body with a based integer, where the parser has a gap of its own (it reads 16#FF_FF as
   * 16#FF and a variable _FF); the expansion's parse error is then the parser's (16 such false errors on the corpus).
   * erlc compiles this file.
   */
  public void testRawBodyWithABasedIntegerIsNotChecked() {
    doTest("-module(main).\n-export([a/1]).\n-define(MASK, 16#FF_FF).\na(X) -> X band ?MASK.\n");
  }

  /** The inner macro of a nested use is the broken part: the error is on the outermost use in the file. */
  public void testNestedMacro() {
    doTest("-module(main).\n-export([a/0]).\n-define(INNER, ()).\n-define(OUTER, ?INNER).\na() -> " + err("OUTER", "')'", "?OUTER") +
           ", ok.\n");
  }

  /** The user is typing: the form has a syntax error of its own, so the layer adds nothing. */
  public void testBrokenFormGetsNoMoreErrors() {
    myFixture.configureByText("main.erl", "-module(main).\n-export([a/0]).\n-define(PAR, ()).\na() -> ?PAR, X = , ok.\n");
    for (var info : myFixture.doHighlighting()) {
      assertFalse(info.getDescription(), String.valueOf(info.getDescription()).startsWith("The expansion of"));
    }
  }

  /** A body that leaves the form unfinished: the error before the final '.' goes on the last use. erlc: syntax error before: '.'. */
  public void testGuardBodyInAnExpression() {
    doTest("-module(main).\n-export([f/1]).\n-define(G(X), is_atom(X); is_integer(X)).\nf(X) -> " + err("G", "'.'", "?G(X)") + ".\n");
  }

  /**
   * {@code f(_) ?AR ok.} with {@code -define(AR, ->)}: the main tree ends the function before the use; the layer sees the
   * use from both pieces and hides their false errors (erlc compiles it; kind k08 of the report).
   */
  public void testArrowMacroAfterAHead() {
    doTest("-module(main).\n-export([f/1]).\n-define(AR, ->).\nf(_) ?AR ok.\n");
  }

  /** A quoted macro name: the message names the macro without its quotes. erlc: syntax error before: ')'. */
  public void testQuotedMacroName() {
    doTest("-module(main).\n-export([a/0]).\n-define('PAR', ()).\na() -> " + err("PAR", "')'", "?'PAR'") + ", ok.\n");
  }

  /** A quoted macro name that is not a variable or an atom unquoted. erlc: syntax error before: ')'. */
  public void testQuotedMacroNameWithASpace() {
    doTest("-module(main).\n-export([a/0]).\n-define('par x', ()).\na() -> " + err("par x", "')'", "?'par x'") + ", ok.\n");
  }

  /**
   * With the check of bodies off (a measurement switch), a raw body with a char literal, one of the parser's known gaps,
   * is checked too. erlc: syntax error before: 1.
   */
  public void testRawBodyWithACharIsCheckedWithTheBodyCheckOff() {
    ErlangMacroLayerExpansionErrors.setCheckBodiesForTests(false, getTestRootDisposable());
    doTest("-module(main).\n-export([a/1]).\n-record(r, {f}).\n-define(PAIRF(N), #r.N, $a, N).\na(X) -> {X, ?PAIRF(" + err("PAIRF", "1", "1") + ")}.\n");
  }

  // ------------------------------------------------------------------------------------------------ the API of the pass

  /** A valid fragment use (a syntax error of the main tree) and a broken use in one form (erlc: 4:17 before ')'). */
  private static final String TWO_USES = "-module(main).\n-export([a/0]).\n-define(PAR, ()).\na() -> foo?PAR, ?PAR, ok.\nfoo() -> ok.\n";

  private static List<String> describe(String text, List<ErlangMacroLayerExpansionErrors.Problem> problems) {
    List<String> r = new ArrayList<>();
    for (ErlangMacroLayerExpansionErrors.Problem p : problems) r.add(p.range().substring(text) + " " + p.message());
    return r;
  }

  private static List<Boolean> replaced(PsiFile file) {
    List<Boolean> r = new ArrayList<>();
    for (PsiErrorElement e : PsiTreeUtil.findChildrenOfType(file, PsiErrorElement.class)) {
      r.add(ErlangMacroLayerExpansionErrors.isReplacedByExpansionError(e));
    }
    return r;
  }

  /** The pass finds the broken use and hides the main tree's error next to the valid fragment use. */
  public void testProblemsAndReplacedError() {
    ErlangFile file = (ErlangFile)myFixture.configureByText("main.erl", TWO_USES);
    assertTrue(ErlangMacroLayerExpansionErrors.mayHaveProblems(file));
    assertEquals(List.of("?PAR The expansion of ?PAR is not valid Erlang: syntax error before: ')'"),
                 describe(TWO_USES, ErlangMacroLayerExpansionErrors.problems(file)));
    assertTrue(replaced(file).contains(true));
  }

  /** With the layer off the pass has nothing to say, and the main tree's errors stay. */
  public void testLayerOff() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, getTestRootDisposable());
    ErlangFile file = (ErlangFile)myFixture.configureByText("main.erl", TWO_USES);
    assertFalse(ErlangMacroLayerExpansionErrors.mayHaveProblems(file));
    assertEquals(List.of(), ErlangMacroLayerExpansionErrors.problems(file));
    List<Boolean> replaced = replaced(file);
    assertFalse(replaced.isEmpty());
    assertFalse(replaced.contains(true));
  }

  /** A header is not a file of the layer: no problems, and its errors stay. */
  public void testHeader() {
    ErlangFile file = (ErlangFile)myFixture.configureByText("main.hrl", "-define(PAR, ()).\na() -> foo?PAR, ?PAR, ok.\nfoo() -> ok.\n");
    assertFalse(ErlangMacroLayerExpansionErrors.mayHaveProblems(file));
    assertEquals(List.of(), ErlangMacroLayerExpansionErrors.problems(file));
    List<Boolean> replaced = replaced(file);
    assertFalse(replaced.isEmpty());
    assertFalse(replaced.contains(true));
  }

  /** A file over the size cap of the copy: the table refuses it, so no problems, and its errors stay. */
  public void testFileOverTheSizeCap() {
    ErlangMacroLayer.setMaxCopyCharsForTests(60, getTestRootDisposable());
    ErlangFile file = (ErlangFile)myFixture.configureByText("main.erl", TWO_USES);
    assertEquals(List.of(), ErlangMacroLayerExpansionErrors.problems(file));
    assertFalse(ErlangMacroLayerExpansionErrors.mayHaveProblems(file));
    List<Boolean> replaced = replaced(file);
    assertFalse(replaced.isEmpty());
    assertFalse(replaced.contains(true));
  }

  /**
   * On the UI thread without a table and without the right to build one: the pass gives no answer (null), may have
   * problems, and hides no error.
   */
  public void testNoTableOnTheUiThread() {
    ErlangMacroLayer.setEdtBuildForTests(false, getTestRootDisposable());
    ErlangFile file = (ErlangFile)myFixture.configureByText("main.erl", TWO_USES);
    assertNull(ErlangMacroLayerExpansionErrors.problems(file));
    assertTrue(ErlangMacroLayerExpansionErrors.mayHaveProblems(file));
    List<Boolean> replaced = replaced(file);
    assertFalse(replaced.isEmpty());
    assertFalse(replaced.contains(true));
  }

  /** A file without macros. */
  public void testFileWithoutMacros() {
    ErlangFile file = (ErlangFile)myFixture.configureByText("main.erl", "-module(main).\n-export([a/0]).\na() -> ok.\n");
    assertEquals(List.of(), ErlangMacroLayerExpansionErrors.problems(file));
    assertFalse(ErlangMacroLayerExpansionErrors.mayHaveProblems(file));
  }

  /** The only form that needs the copy has a syntax error of its own (being typed): nothing to check. */
  public void testOnlyFormBeingTyped() {
    ErlangFile file = (ErlangFile)myFixture.configureByText("main.erl", "-module(main).\n-export([a/0]).\n-define(PAR, ()).\na() -> ?PAR, X = , ok.\n");
    assertEquals(List.of(), ErlangMacroLayerExpansionErrors.problems(file));
    assertFalse(ErlangMacroLayerExpansionErrors.mayHaveProblems(file));
  }

  /** After an edit, the last table answers: a file whose last table had no macros has no problems. */
  public void testStaleTableWithoutMacros() {
    ErlangFile file = (ErlangFile)myFixture.configureByText("main.erl", "-module(main).\n-export([a/0]).\na() -> ok.<caret>\n");
    assertEquals(List.of(), ErlangMacroLayerExpansionErrors.problems(file));
    myFixture.type("\n");
    com.intellij.psi.PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
    assertFalse(ErlangMacroLayerExpansionErrors.mayHaveProblems(file));
  }

  /** After an edit, the last table answers: a file whose last table had a form that needs the copy may have problems. */
  public void testStaleTableWithAFormThatNeedsTheCopy() {
    ErlangFile file = (ErlangFile)myFixture.configureByText("main.erl", TWO_USES.replace("ok.\nfoo", "ok.<caret>\nfoo"));
    assertEquals(1, ErlangMacroLayerExpansionErrors.problems(file).size());
    myFixture.type("\n");
    com.intellij.psi.PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
    assertTrue(ErlangMacroLayerExpansionErrors.mayHaveProblems(file));
  }

  /** Nested uses: a predefined macro and the same macro twice. erlc: syntax error before: ')'. */
  public void testNestedPredefinedAndRepeatedMacro() {
    doTest("-module(main).\n-export([a/0]).\n-define(INNER, ()).\n-define(OUTER, {?LINE, ?INNER, ?INNER}).\na() -> " +
           err("OUTER", "')'", "?OUTER") + ".\n");
  }

  private static final String HEAD = "-module(main).\n-export([a/0]).\n";

  /** The problems that the pass reports for the file, as "use message". */
  private List<String> problems(String text) {
    ErlangFile file = (ErlangFile)myFixture.configureByText("main.erl", text);
    List<ErlangMacroLayerExpansionErrors.Problem> problems = ErlangMacroLayerExpansionErrors.problems(file);
    assertNotNull("the pass answered", problems);
    return describe(text, problems);
  }

  private static String message(String macro, String before) {
    return "The expansion of ?" + macro + " is not valid Erlang: syntax error before: " + before;
  }

  /** A valid fragment use: no problem, and the pass hides none of the main tree's errors (the copy does). */
  public void testValidFragmentUseIsNotReplacedByAnExpansionError() {
    ErlangFile file = (ErlangFile)myFixture.configureByText("main.erl", ErlangMacroUseTest.OWNER);
    assertEquals(List.of(), ErlangMacroLayerExpansionErrors.problems(file));
    List<Boolean> replaced = replaced(file);
    assertFalse(replaced.isEmpty());
    assertFalse(replaced.contains(true));
  }

  /** A stray ')' that starts the file is the file's own error and stays; erlc reports it and the broken use (4:18). */
  public void testErrorAtTheStartOfTheFileStays() {
    String text = ")\n" + TWO_USES;
    ErlangFile file = (ErlangFile)myFixture.configureByText("main.erl", text);
    assertEquals(List.of("?PAR " + message("PAR", "')'")), describe(text, ErlangMacroLayerExpansionErrors.problems(file)));
    List<PsiErrorElement> errors = new ArrayList<>(PsiTreeUtil.findChildrenOfType(file, PsiErrorElement.class));
    assertEquals(0, errors.get(0).getTextRange().getStartOffset());
    assertFalse(ErlangMacroLayerExpansionErrors.isReplacedByExpansionError(errors.get(0)));
  }

  /** A broken macro as the argument of another macro: the error is on the outer use. erlc: 5:13 before ')'. */
  public void testBrokenMacroAsAnArgument() {
    assertEquals(List.of("?ID(?PAR) " + message("ID", "')'")),
                 problems(HEAD + "-define(PAR, ()).\n-define(ID(X), X).\na() -> ?ID(?PAR), ok.\n"));
  }

  /** A map field macro in a list, a binary, a tuple and parentheses. erlc: syntax error before: '=>' in each. */
  public void testMapAssociationOutsideAMap() {
    for (String use : List.of("[?A]", "<<?A>>", "{?A}", "(?A)")) {
      assertEquals(use, List.of("?A " + message("A", "'=>'")), problems(HEAD + "-define(A, a => 1).\na() -> " + use + ".\n"));
    }
  }

  /** The same inside a map and a map update: erlc compiles both. */
  public void testMapAssociationInsideAMap() {
    assertEquals(List.of(), problems(HEAD + "-define(A, a => 1).\na() -> #{?A}.\n"));
    assertEquals(List.of(), problems(HEAD + "-define(A, a => 1).\na() -> X = #{}, X#{?A}.\n"));
  }

  /**
   * #2245: a macro alone inside #{...} that does not expand to a map entry (k => v / k := v) is rejected by erlc
   * ("syntax error before: '}'"), so the editor must report an error on it.
   */
  public void testMacroNotExpandingToMapEntry() {
    String[] invalid = {
      "-module(main).\n-export([f/0]).\n-define(K, k).\nf() -> #{?K}.\n",
      "-module(main).\n-export([f/0]).\nf() -> #{?MODULE}.\n",
    };
    List<String> accepted = new ArrayList<>();
    for (String text : invalid) {
      myFixture.configureByText("main.erl", text);
      List<HighlightInfo> errors = myFixture.doHighlighting(HighlightSeverity.ERROR);
      if (errors.isEmpty()) accepted.add(text.trim());
    }
    assertEmpty("Expected syntax/expansion error for macro that does not expand to a map entry", accepted);
  }

  /**
   * Non-entry macros in map constructions, updates, patterns, comma-separated entries, parameterized macros,
   * and macros expanding to predefined macros all report syntax errors before '}' or ','; valid entry macros do not.
   */
  public void testMapEntryMacroExpansionErrors() {
    assertEquals(List.of("?K " + message("K", "'}'")), problems(HEAD + "-define(K, k).\na() -> #{?K}.\n"));
    assertEquals(List.of("?K " + message("K", "','")), problems(HEAD + "-define(K, k).\na() -> #{?K, a => 1}.\n"));
    assertEquals(List.of("?K " + message("K", "'}'")), problems(HEAD + "-define(K, k).\na() -> #{a => 1, ?K}.\n"));
    assertEquals(List.of("?F(1) " + message("F", "'}'")), problems(HEAD + "-define(F(X), X).\na() -> #{?F(1)}.\n"));
    assertEquals(List.of("?K " + message("K", "'}'")), problems(HEAD + "-define(K, k).\na() -> X = #{}, X#{?K}.\n"));
    assertEquals(List.of("?K " + message("K", "'}'")), problems(HEAD + "-define(K, k).\na() -> case #{} of #{?K} -> ok end.\n"));
    assertEquals(List.of("?K " + message("K", "'}'")), problems(HEAD + "-define(K, ?MODULE).\na() -> #{?K}.\n"));
    assertEquals(List.of(), problems(HEAD + "-define(E, a => 1).\na() -> X = #{?E}, X#{?E, b => 2}.\n"));
    assertEquals(List.of(), problems(HEAD + "-define(F(V), a => V).\na() -> #{?F(1)}.\n"));
    assertEquals(List.of(), problems(HEAD + "-define(M, a := 1).\na() -> case #{} of #{?M} -> ok end.\n"));
    assertEquals(List.of(), problems(HEAD + "-define(K, k).\na() -> #{?K => 1, a => ?K}.\n"));
  }

  /** Predefined macros can never expand to a map entry: flagged directly by the annotator even when the layer is off. */
  public void testPredefinedMacroAsMapEntry() {
    String err = "Map entry requires '=>' or ':='";
    doTest("-module(main).\n-export([f/1]).\n-define(M, #{?MODULE}).\n" +
           "f(X) ->\n" +
           "  #{<error descr=\"" + err + "\">?MODULE</error>},\n" +
           "  #{<error descr=\"" + err + "\">?LINE</error>, a => 1},\n" +
           "  #{a => 1, <error descr=\"" + err + "\">?FILE</error>},\n" +
           "  X#{<error descr=\"" + err + "\">?MODULE</error>},\n" +
           "  #{<error descr=\"" + err + "\">?FEATURE_ENABLED(maybe_expr)</error>},\n" +
           "  case X of #{<error descr=\"" + err + "\">?MODULE</error>} -> ok; #{?MODULE := 1} -> ok end,\n" +
           "  #{?MODULE => 1, a => ?MODULE}.\n");
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, getTestRootDisposable());
    doTest("-module(main).\n-export([f/0]).\nf() -> #{<error descr=\"" + err + "\">?MODULE</error>}.\n");
  }

  /** Redefined predefined macros (e.g. -undef(MODULE). -define(MODULE, a => 1).) are valid map entries and must not be flagged. */
  public void testRedefinedPredefinedMacroAsMapEntry() {
    doTest("-module(main).\n-export([f/0]).\n-undef(MODULE).\n-define(MODULE, a => 1).\nf() -> #{?MODULE}.\n");
    assertEquals(List.of(), problems(HEAD + "-undef(MODULE).\n-define(MODULE, a => 1).\n-define(K, ?MODULE).\na() -> #{?K}.\n"));
  }

  /** Predefined bare map entries inside conditional compilation branches (such as inactive -ifdef) are not flagged. */
  public void testPredefinedMacroAsMapEntryInConditionalBranch() {
    doTest("-module(main).\n-ifdef(NO_SUCH_FLAG).\nf() -> #{?MODULE}.\n-endif.\n");
  }

  /** A header's including module may redefine a predefined macro, so headers are not flagged for bare predefined map entries. */
  public void testPredefinedMacroAsMapEntryInHeader() {
    myFixture.configureByText("m.hrl", "f() -> #{?MODULE}.\n");
    myFixture.checkHighlighting(false, false, false);
  }

  /** Intervening comments between a bare map-entry macro and '}' or ',' do not suppress the error. */
  public void testBareMapEntryMacroWithTrailingComment() {
    String err = "Map entry requires '=>' or ':='";
    doTest("-module(main).\n-export([f/0]).\nf() -> #{<error descr=\"" + err + "\">?MODULE</error> % comment\n}.\n");
    assertEquals(List.of("?K " + message("K", "'}'")), problems(HEAD + "-define(K, k).\na() -> #{?K % comment\n}.\n"));
    assertEquals(List.of("?K " + message("K", "'}'")), problems(HEAD + "-define(K, ?MODULE).\na() -> #{?K % comment\n}.\n"));
  }

  /** A variable after the body: erlc prints it without quotes. erlc: 4:16 syntax error before: V. */
  public void testVariableAfterTheBody() {
    assertEquals(List.of("?Q " + message("Q", "V")), problems(HEAD + "-define(Q, ok V).\na() -> V = 1, ?Q.\n"));
  }

  /** A space between '?' and the name. erlc: 4:10 syntax error before: ')'. */
  public void testSpaceAfterTheQuestionMark() {
    assertEquals(List.of("? PAR " + message("PAR", "')'")), problems(HEAD + "-define(PAR, ()).\na() -> ? PAR, ok.\n"));
  }

  /** A name with '_', '@' and a digit. erlc: 4:9 syntax error before: ')'. */
  public void testNameWithUnderscoreAtAndDigit() {
    assertEquals(List.of("?PA_R@1 " + message("PA_R@1", "')'")), problems(HEAD + "-define(PA_R@1, ()).\na() -> ?PA_R@1, ok.\n"));
  }

  /** A nested macro with an empty body next to the broken one. erlc: 6:9 syntax error before: ')'. */
  public void testEmptyNestedBody() {
    assertEquals(List.of("?OUTER " + message("OUTER", "')'")),
                 problems(HEAD + "-define(E, ).\n-define(INNER, ()).\n-define(OUTER, {?E ?INNER}).\na() -> ?OUTER.\n"));
  }

  /** A broken use as the argument of a call. erlc: 4:11 syntax error before: ')'. */
  public void testBrokenUseAsACallArgument() {
    assertEquals(List.of("?PAR " + message("PAR", "')'")), problems(HEAD + "-define(PAR, ()).\na() -> f(?PAR).\nf(_) -> ok.\n"));
  }

  /** A body that ends with ';' before the end of the form. erlc: 4:10 syntax error before: '.'. */
  public void testSemicolonBodyBeforeTheEnd() {
    assertEquals(List.of("?C " + message("C", "'.'")), problems(HEAD + "-define(C, ok;).\na() -> ?C.\n"));
  }

  /** Two definitions in -ifdef branches: the expansion is not sure, so no problem (erlc compiles the file). */
  public void testDefinitionsInIfdefBranches() {
    assertEquals(List.of(), problems(HEAD + "-ifdef(X).\n-define(PAR, ()).\n-else.\n-define(PAR, (ok)).\n-endif.\n" +
                                     "a() -> ?PAR, ok.\n"));
  }

  private static String circular(String macro) {
    return "The expansion of ?" + macro + " is not valid Erlang: circular macro '" + macro + "'";
  }

  /** A circular use in the second piece of a form that the main tree splits at foo?PAR. erlc: 5:18 circular macro 'C'. */
  public void testCircularMacroAfterAFragmentUse() {
    assertEquals(List.of("?C " + circular("C")),
                 problems(HEAD + "-define(PAR, ()).\n-define(C, ?C).\na() -> foo?PAR, ?C.\nfoo() -> ok.\n"));
  }

  /** A circular use of a quoted name: the message names the use as written. erlc: 4:9 circular macro 'C c'. */
  public void testCircularMacroWithAQuotedName() {
    assertEquals(List.of("?'C c' The expansion of ?'C c' is not valid Erlang: circular macro 'C c'"), problems(HEAD + "-define('C c', ?'C c').\na() -> ?'C c'.\n"));
  }

  /** A circular use with a space after the '?'. erlc: 4:10 circular macro 'C'. */
  public void testCircularMacroWithASpaceAfterTheQuestionMark() {
    assertEquals(List.of("? C " + circular("C")), problems(HEAD + "-define(C, ?C).\na() -> ? C.\n"));
  }

  /** A broken use as a top-level form: the error is on the use, and replaces the main tree's. erlc: 4:2 before '('. */
  public void testBrokenUseAsATopLevelForm() {
    String text = HEAD + "-define(PAR, ()).\n?PAR.\na() -> ok.\n";
    assertEquals(List.of("?PAR " + message("PAR", "'('")), problems(text));
    assertEquals(List.of(true), replaced(myFixture.getFile()));
  }

  /** Two uses side by side: the error is on the first, and replaces the main tree's. erlc: 4:9 before ')'. */
  public void testTwoUsesSideBySide() {
    String text = HEAD + "-define(PAR, ()).\na() -> ?PAR ?PAR.\n";
    assertEquals(List.of("?PAR " + message("PAR", "')'")), problems(text));
    assertEquals(List.of(true), replaced(myFixture.getFile()));
  }

  // ------------------------------------------------------------------------------------------------ epp's own errors

  /** erlc: undefined macro 'NOPE', also in a fragment position (the syntax error stays: nothing can expand the form). */
  public void testUndefinedMacroInFragmentPosition() {
    myFixture.enableInspections(new org.intellij.erlang.inspection.ErlangUnresolvedMacrosInspection());
    doTest("-module(main).\n-export([a/0]).\na() -> foo<error descr=\"Unresolved macros '?NOPE'\">?NOPE</error><error descr=\"'.' unexpected\">.</error>\nfoo() -> ok.\n");
  }

  /** erlc: argument mismatch for macro 'ID'. */
  public void testArgumentMismatch() {
    myFixture.enableInspections(new org.intellij.erlang.inspection.ErlangUnresolvedMacrosInspection());
    doTest("-module(main).\n-export([a/0]).\n-define(ID(X), X).\na() -> <error descr=\"Argument mismatch for macro '?ID': no definition takes 2 arguments\">?ID</error>(1, 2).\n");
  }

  /** A definition without parameters takes any argument list (epp leaves it as a call): no mismatch. */
  public void testNoMismatchForADefinitionWithoutParameters() {
    myFixture.enableInspections(new org.intellij.erlang.inspection.ErlangUnresolvedMacrosInspection());
    doTest("-module(main).\n-export([a/0]).\n-define(F, fun(X) -> X end).\na() -> ?F(1).\n");
  }

  /**
   * #2322: empty parentheses inside a macro call argument that erlc rejects after expansion
   * ("syntax error before: ')'") must be reported as an error in the editor.
   */
  public void testEmptyParenthesesInMacroCallArgument() {
    String[] invalid = {
      "-module(main).\n-export([a/0]).\n-define(ID(X), X).\ng(Y) -> Y.\na() -> ?ID(g(())).\n",
      "-module(main).\n-export([b/0]).\n-define(ID(X), X).\nb() -> ?ID(()).\n",
    };
    List<String> accepted = new ArrayList<>();
    for (String text : invalid) {
      myFixture.configureByText("main.erl", text);
      List<HighlightInfo> errors = myFixture.doHighlighting(HighlightSeverity.ERROR);
      if (errors.isEmpty()) accepted.add(text.trim());
    }
    assertEmpty("Expected syntax/expansion error for empty parentheses in macro call argument", accepted);
  }
}
