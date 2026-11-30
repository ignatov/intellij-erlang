package org.intellij.erlang.macrolayer;

import com.intellij.codeInsight.TargetElementUtil;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.psi.PsiDocumentManager;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.refactoring.BaseRefactoringProcessor;
import com.intellij.testFramework.LightProjectDescriptor;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.nio.file.Paths;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import static org.intellij.erlang.macrolayer.LayerTestSupport.*;

/**
 * Round 5: rename of names that macros make or use, on testData/macroLayer/nav. The fixture renames on the UI
 * thread, so these tests let the layer build there (in the IDE the usage search of rename runs in the background).
 * Every expected result was compiled with erlc (see DEFECTS5-REPORT.md).
 */
public class ErlangMacroLayerRenameTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private final Map<String, PsiFile> myFiles = new LinkedHashMap<>();
  private final Map<String, String> myOriginal = new LinkedHashMap<>();

  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return descriptor();
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    setUpProjectSdk();
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    ErlangMacroLayer.setEdtBuildForTests(true, getTestRootDisposable());
    for (String n : List.of("h.hrl", "i.erl", "i2.erl", "s.erl")) {
      myOriginal.put(n, read(Paths.get("testData/macroLayer/nav", n)));
      myFiles.put(n, myFixture.addFileToProject("nav/" + n, myOriginal.get(n)));
    }
  }

  private void highlightAll() {
    for (PsiFile f : myFiles.values()) {
      myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
      myFixture.doHighlighting();
    }
  }

  /** Renames the element that go-to or rename takes at marker+shift. */
  private void rename(String file, String marker, int shift, String newName) {
    highlightAll();
    PsiFile f = myFiles.get(file);
    int at = f.getText().indexOf(marker);
    assertTrue(marker, at >= 0);
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    myFixture.getEditor().getCaretModel().moveToOffset(at + shift);
    PsiElement target = TargetElementUtil.findTargetElement(myFixture.getEditor(),
      TargetElementUtil.ELEMENT_NAME_ACCEPTED | TargetElementUtil.REFERENCED_ELEMENT_ACCEPTED);
    assertNotNull("no target at " + marker, target);
    myFixture.renameElement(target, newName);
    PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
  }

  /** The texts expected after the rename: the originals with the given replacements, per file ("file", "from", "to"). */
  private void assertTexts(String... edits) {
    Map<String, String> expected = new LinkedHashMap<>(myOriginal);
    for (int i = 0; i < edits.length; i += 3) {
      String text = expected.get(edits[i]);
      assertTrue(edits[i] + " has no " + edits[i + 1], text.contains(edits[i + 1]));
      expected.put(edits[i], text.replace(edits[i + 1], edits[i + 2]));
    }
    for (String n : myFiles.keySet()) assertEquals(n, expected.get(n), myFiles.get(n).getText());
  }

  // ------------------------------------------------------------------------------------------------ same file

  public void testFunctionNamedInSameFileMacroBody() {
    rename("s.erl", "fixed()}", 0, "fixed2");
    assertTexts("s.erl", "fixed() -> ok)", "fixed2() -> ok)", "s.erl", "made/0, fixed/0", "made/0, fixed2/0",
                "s.erl", "{made(), fixed()}", "{made(), fixed2()}");
  }

  public void testFunctionNamedInMacroArgument() {
    rename("s.erl", "made(), fixed()", 0, "made2");
    assertTexts("s.erl", "?MK(made).", "?MK(made2).", "s.erl", "made/0, fixed/0", "made2/0, fixed/0",
                "s.erl", "{made(), fixed()}", "{made2(), fixed()}");
  }

  public void testRecordMadeBySameFileMacroBody() {
    rename("s.erl", "#mr{", 1, "mr2");
    assertTexts("s.erl", "-record(mr, {mf})", "-record(mr2, {mf})", "s.erl", "#mr{mf = 1}", "#mr2{mf = 1}");
  }

  public void testFieldMadeBySameFileMacroBody() {
    rename("s.erl", "mf = 1", 0, "mf2");
    assertTexts("s.erl", "-record(mr, {mf})", "-record(mr, {mf2})", "s.erl", "#mr{mf = 1}", "#mr{mf2 = 1}");
  }

  /** #1486: after the fragment macro {@code setup?PAR}, the export of a function named by a macro argument is renamed too. */
  public void testFunctionNamedInMacroArgumentAfterFragmentMacro() throws Exception {
    myOriginal.put("greet.erl", read(Paths.get("testData/macroLayer/nav", "greet.erl")));
    myFiles.put("greet.erl", myFixture.addFileToProject("nav/greet.erl", myOriginal.get("greet.erl")));
    rename("greet.erl", "?DEF(hello)", 5, "hello2");
    assertTexts("greet.erl", "?DEF(hello).", "?DEF(hello2).", "greet.erl", "hello/0", "hello2/0",
                "greet.erl", "  hello(),", "  hello2(),");
  }

  /** #1604: the call in a later clause, after the fragment macro {@code setup?PAR} in an earlier one, is renamed too. */
  public void testFunctionNamedInMacroArgumentCalledInLaterClause() throws Exception {
    myOriginal.put("greet2.erl", read(Paths.get("testData/macroLayer/nav", "greet2.erl")));
    myFiles.put("greet2.erl", myFixture.addFileToProject("nav/greet2.erl", myOriginal.get("greet2.erl")));
    rename("greet2.erl", "?DEF(hello)", 5, "hello2");
    assertTexts("greet2.erl", "?DEF(hello).", "?DEF(hello2).", "greet2.erl", "hello/0", "hello2/0",
                "greet2.erl", "  hello().", "  hello2().");
  }

  /** #1823: from the argument of {@code ?TY(t).} that names a local type, its use in the spec is renamed too. */
  public void testTypeNamedInMacroArgument() {
    String text = "-module(ty).\n-export([f/0]).\n-define(TY(N), -type N() :: integer()).\n?TY(t).\n-spec f() -> t().\nf() -> 1.\n";
    myOriginal.put("ty.erl", text);
    myFiles.put("ty.erl", myFixture.addFileToProject("nav/ty.erl", text));
    rename("ty.erl", "?TY(t)", 4, "t2");
    assertTexts("ty.erl", "?TY(t).", "?TY(t2).", "ty.erl", "-> t().", "-> t2().");
  }

  /**
   * #1819: the macro argument names both two/0 (made by the macro) and the callee of two(1), which a plain clause
   * makes two/1. Renaming from the argument renames both arities: the export, the call two() and the plain clause.
   * Before the fix only two/1 and the argument were renamed, and erlc then reported "function two/0 undefined".
   */
  public void testFunctionNamedInMacroArgumentWithAPlainClauseOfAnotherArity() throws Exception {
    myOriginal.put("two.erl", read(Paths.get("testData/macroLayer/nav", "two.erl")));
    myFiles.put("two.erl", myFixture.addFileToProject("nav/two.erl", myOriginal.get("two.erl")));
    rename("two.erl", "?TWO(two)", 6, "three");
    assertTexts("two.erl", "-export([two/0", "-export([three/0", "two.erl", "?TWO(two).", "?TWO(three).",
                "two.erl", "two(_) -> ok.", "three(_) -> ok.", "two.erl", "go() -> two().", "go() -> three().");
  }

  /** #1819: renaming from the plain clause two(_) renames the made two/0 too, whose name is the callee of two(1). */
  public void testPlainFunctionCalledByMacroArgumentThatMakesAnotherArity() throws Exception {
    myOriginal.put("two.erl", read(Paths.get("testData/macroLayer/nav", "two.erl")));
    myFiles.put("two.erl", myFixture.addFileToProject("nav/two.erl", myOriginal.get("two.erl")));
    rename("two.erl", "two(_) -> ok.", 0, "three");
    assertTexts("two.erl", "-export([two/0", "-export([three/0", "two.erl", "?TWO(two).", "?TWO(three).",
                "two.erl", "two(_) -> ok.", "three(_) -> ok.", "two.erl", "go() -> two().", "go() -> three().");
  }

  /** #1819: renaming from the call two() of the made two/0 renames the plain two/1 that its name calls too. */
  public void testMadeFunctionCallWithAPlainClauseOfAnotherArity() throws Exception {
    myOriginal.put("two.erl", read(Paths.get("testData/macroLayer/nav", "two.erl")));
    myFiles.put("two.erl", myFixture.addFileToProject("nav/two.erl", myOriginal.get("two.erl")));
    rename("two.erl", "go() -> two().", 8, "three");
    assertTexts("two.erl", "-export([two/0", "-export([three/0", "two.erl", "?TWO(two).", "?TWO(three).",
                "two.erl", "two(_) -> ok.", "three(_) -> ok.", "two.erl", "go() -> two().", "go() -> three().");
  }

  /** The made name of a macro that does not call the plain function of another arity renames only the made function. */
  public void testMadeFunctionNextToAPlainClauseOfAnotherArityItDoesNotCall() {
    String text = "-module(two2).\n-export([two/0, go/0]).\n\n-define(TWO(N), N() -> ok).\n\n?TWO(two).\ntwo(_) -> ok.\n\n" +
                  "go() -> two(), two(1).\n";
    myOriginal.put("two2.erl", text);
    myFiles.put("two2.erl", myFixture.addFileToProject("nav/two2.erl", text));
    rename("two2.erl", "?TWO(two)", 5, "three");
    assertTexts("two2.erl", "-export([two/0", "-export([three/0", "two2.erl", "?TWO(two).", "?TWO(three).",
                "two2.erl", "go() -> two(),", "go() -> three(),");
  }

  /** #1820: from a quoted macro argument, {@code 'big order'} in {@code ?TEST('big order', ok)}, the export and the call too. */
  public void testFunctionNamedInQuotedMacroArgument() {
    String text = """
      -module(q).
      -export(['big order'/0, go/0]).
      -define(TEST(N, B), N() -> B).
      ?TEST('big order', ok).
      go() -> 'big order'().
      """;
    myOriginal.put("q.erl", text);
    myFiles.put("q.erl", myFixture.addFileToProject("nav/q.erl", text));
    rename("q.erl", "?TEST('big order'", 7, "huge order");
    assertTexts("q.erl", "?TEST('big order'", "?TEST('huge order'", "q.erl", "['big order'/0", "['huge order'/0",
                "q.erl", "-> 'big order'()", "-> 'huge order'()");
  }

  // ------------------------------------------------------------------------------------------------ header used by two files

  public void testFunctionNamedInHeaderMacroBody() {
    rename("i.erl", "hfixed()}", 0, "hfixed2");
    assertTexts("h.hrl", "hfixed() -> ok)", "hfixed2() -> ok)",
                "i.erl", "hmade/0, hfixed/0", "hmade/0, hfixed2/0", "i.erl", "{hmade(), hfixed()}", "{hmade(), hfixed2()}",
                "i2.erl", "hmade/0, hfixed/0", "hmade/0, hfixed2/0", "i2.erl", "{hmade(), hfixed()}", "{hmade(), hfixed2()}");
  }

  public void testRecordAndFieldMadeByHeaderMacroBody() {
    rename("i.erl", "#hmr{", 1, "hmr2");
    assertTexts("h.hrl", "-record(hmr, {hmf})", "-record(hmr2, {hmf})",
                "i.erl", "#hmr{hmf = 1}", "#hmr2{hmf = 1}", "i2.erl", "#hmr{hmf = 1}", "#hmr2{hmf = 1}");
  }

  public void testFieldMadeByHeaderMacroBody() {
    rename("i.erl", "hmf = 1", 0, "hmf2");
    assertTexts("h.hrl", "-record(hmr, {hmf})", "-record(hmr, {hmf2})",
                "i.erl", "#hmr{hmf = 1}", "#hmr{hmf2 = 1}", "i2.erl", "#hmr{hmf = 1}", "#hmr{hmf2 = 1}");
  }

  public void testVariableFromHeaderMacroBody() {
    rename("i.erl", "Xh.\n", 0, "Xh2");
    assertTexts("h.hrl", "Xh = 1", "Xh2 = 1", "i.erl", "?H_X, Xh.", "?H_X, Xh2.", "i2.erl", "?H_X, Xh.", "?H_X, Xh2.");
  }

  /** Another includer already has the new name in a function that uses the macro: a conflict, and nothing changes. */
  public void testVariableFromHeaderMacroBodyConflict() {
    PsiFile i3 = myFixture.addFileToProject("nav/i3.erl", "-module(i3).\n-include(\"h.hrl\").\n-export([k/1]).\nk(Xh2) -> ?H_X, Xh2.\n");
    try {
      rename("i.erl", "Xh.\n", 0, "Xh2");
      fail("no conflict");
    }
    catch (BaseRefactoringProcessor.ConflictsInTestsException e) {
      System.out.println("LAYER-REN conflict: " + e.getMessages());
      assertTrue(e.getMessages().toString(), e.getMessages().toString().contains("i3.erl"));
    }
    assertTexts();
    assertEquals("-module(i3).\n-include(\"h.hrl\").\n-export([k/1]).\nk(Xh2) -> ?H_X, Xh2.\n", i3.getText());
  }

  /**
   * The body of H_CALL calls h_target/1, which both includers define. Renaming the function of one includer would
   * either leave the header calling the old name (master: i.erl stops compiling) or change the header for i2.erl too.
   */
  public void testFunctionCalledInSharedHeaderMacroBodyConflicts() {
    try {
      rename("i.erl", "h_target(X) -> X.", 0, "h_target2");
      fail("no conflict");
    }
    catch (BaseRefactoringProcessor.ConflictsInTestsException e) {
      System.out.println("LAYER-REN conflict: " + e.getMessages());
      assertTrue(e.getMessages().toString(), e.getMessages().toString().contains("i2.erl"));
    }
    assertTexts();
  }

  /** The macro is used only by one includer: renaming its function also renames the call in the header body. */
  public void testFunctionCalledInHeaderMacroBodyOfOneIncluder() {
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      try {
        myFiles.get("i2.erl").getVirtualFile().delete(this);
      }
      catch (java.io.IOException e) {
        throw new RuntimeException(e);
      }
    });
    myFiles.remove("i2.erl");
    myOriginal.remove("i2.erl");
    rename("i.erl", "h_target(X) -> X.", 0, "h_target2");
    assertTexts("h.hrl", "h_target(X))", "h_target2(X))", "i.erl", "h_target(X) -> X.", "h_target2(X) -> X.",
                "i.erl", "?H_CALL(h_target(Q))", "?H_CALL(h_target2(Q))");
  }
}
