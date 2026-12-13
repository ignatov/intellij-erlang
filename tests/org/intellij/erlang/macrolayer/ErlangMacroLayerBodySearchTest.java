package org.intellij.erlang.macrolayer;

import com.intellij.openapi.Disposable;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.editor.Document;
import com.intellij.openapi.util.Disposer;
import com.intellij.openapi.util.TextRange;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.*;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.testFramework.DumbModeTestUtils;
import com.intellij.testFramework.LightProjectDescriptor;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.parser.macro.ErlangMacroExpander;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.Nullable;

import java.util.ArrayList;
import java.util.List;
import java.util.Set;

import static org.intellij.erlang.macrolayer.LayerTestSupport.*;

/** Direct tests of {@link ErlangMacroLayerBodySearch}: resolve inside -define bodies, header origins, includers and reference matching. */
public class ErlangMacroLayerBodySearchTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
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

  private static PsiElement leafAt(PsiFile file, String marker) {
    int offset = file.getText().indexOf(marker);
    assertTrue("marker not found: " + marker, offset >= 0);
    PsiElement leaf = file.findElementAt(offset);
    assertNotNull("no leaf at: " + marker, leaf);
    return leaf;
  }

  public void testResolveInMacroBodyGuards() throws Exception {
    ErlangFile erl = (ErlangFile)myFixture.addFileToProject("guards.erl", """
      -module(guards).
      -export([f/0]).
      -define(CALL, target(), ok).
      -define(EMPTY, ).
      f() -> ?CALL.
      target() -> ok.
      """);
    PsiElement callLeaf = leafAt(erl, "target()");

    // EDT with EDT build disallowed returns empty
    assertEmpty(ErlangMacroLayerBodySearch.resolveInMacroBody(callLeaf));

    // EDT with EDT build allowed resolves
    Disposable edt = Disposer.newDisposable();
    try {
      ErlangMacroLayer.setEdtBuildForTests(true, edt);
      List<PsiElement> edtTargets = ErlangMacroLayerBodySearch.resolveInMacroBody(callLeaf);
      assertEquals(1, edtTargets.size());
      assertSame(erl.getFunction("target", 0), edtTargets.get(0));
    }
    finally {
      Disposer.dispose(edt);
    }

    // Layer disabled returns empty
    Disposable off = Disposer.newDisposable();
    try {
      ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, off);
      assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(callLeaf)));
    }
    finally {
      Disposer.dispose(off);
    }

    // Empty element (textLength == 0) returns empty
    PsiFile emptyFile = PsiFileFactory.getInstance(getProject()).createFileFromText("empty.erl", ErlangFileType.MODULE, "", 0, false);
    assertEquals(0, emptyFile.getTextLength());
    assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(emptyFile)));

    // Non-Erlang file returns empty
    PsiFile txt = myFixture.addFileToProject("plain.txt", "target()");
    assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(leafAt(txt, "target"))));

    // Copy file (COPY_OF != null) returns empty
    ErlangMacroLayer.Copy copy = inBackground(() -> ErlangMacroLayer.getCopy(erl, "test"));
    assertNotNull(copy);
    assertNotNull(copy.copyFile);
    assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(leafAt(copy.copyFile, "target"))));

    // Dumb mode returns empty
    DumbModeTestUtils.runInDumbModeSynchronously(getProject(), () -> {
      try {
        assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(callLeaf)));
      }
      catch (Exception e) {
        throw new RuntimeException(e);
      }
    });

    // Leaf outside any -define returns empty
    assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(leafAt(erl, "ok."))));

    // Leaf in macro name (outside MacrosBody) returns empty
    assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(leafAt(erl, "CALL,"))));

    // Non-physical header (getVirtualFile() == null) returns empty
    PsiFile nonPhysicalHeader = PsiFileFactory.getInstance(getProject())
      .createFileFromText("np.hrl", ErlangFileType.HEADER, "-define(NP, foo()).\n", 0, false);
    assertNull(nonPhysicalHeader.getOriginalFile().getVirtualFile());
    assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(leafAt(nonPhysicalHeader, "foo"))));

    // Header comment inside -define body has no headerOrigin and returns empty
    PsiFile commentHeader = myFixture.addFileToProject("comment.hrl", """
      -define(CM,
        foo(),
        % comment_token
        bar()).
      """);
    PsiElement commentLeaf = leafAt(commentHeader, "% comment_token");
    assertNotNull(PsiTreeUtil.getParentOfType(commentLeaf, ErlangMacrosBody.class));
    assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(commentLeaf)));
  }

  public void testResolveInMacroBodyPolyAndNonPolyAndEdgeCases() throws Exception {
    ErlangFile erl = (ErlangFile)myFixture.addFileToProject("bodies.erl", """
      -module(bodies).
      -export([f/1, g/0]).
      -record(rec, {a}).
      -define(USE_REC, #rec{}, ok).
      -define(USE_FN, target(), ok).
      -define(USE_VAR, X, ok).
      -define(USE_MISSING, missing_fn(), ok).
      -define(USE_NUM, 42, ok).
      -define(USE_BAD, target(), ok).
      f(X) -> ?USE_REC, ?USE_FN, ?USE_VAR, ?USE_MISSING, ?USE_NUM.
      g() -> ?USE_BAD + ).
      target() -> ok.
      """);

    // Non-PsiPolyVariantReference: record reference (#rec{}) resolves via ref.resolve()
    List<PsiElement> recTargets = inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(leafAt(erl, "rec{}")));
    assertEquals(1, recTargets.size());
    assertSame(erl.getRecord("rec"), recTargets.get(0));

    // PsiPolyVariantReference with empty multiResolve(false) falling back to ref.resolve(): function call
    List<PsiElement> fnTargets = inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(leafAt(erl, "target(), ok).\n-define(USE_VAR")));
    assertEquals(1, fnTargets.size());
    assertSame(erl.getFunction("target", 0), fnTargets.get(0));

    // PsiPolyVariantReference with non-empty multiResolve(false): variable reference
    List<PsiElement> varTargets = inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(leafAt(erl, "X, ok")));
    assertEquals(1, varTargets.size());
    assertInstanceOf(varTargets.get(0), ErlangQVar.class);
    assertEquals("X", varTargets.get(0).getText());

    // PsiPolyVariantReference with empty multiResolve and null resolve -> real == null
    assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(leafAt(erl, "missing_fn"))));

    // Token with no PsiReference at expanded site (numeric literal)
    assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(leafAt(erl, "42"))));

    // Macro expanded inside a form with a syntax error (!copy.isClean) -> skipped
    assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(leafAt(erl, "target(), ok).\nf("))));

    // Copy with no expanded forms (copy != null && copy.copyFile == null) -> returns empty
    Disposable edt = Disposer.newDisposable();
    try {
      ErlangMacroLayer.setEdtBuildForTests(true, edt);
      ErlangFile unusedMacro = (ErlangFile)myFixture.addFileToProject("unused_macro.erl", """
        -module(unused_macro).
        -define(UNUSED, helper(), ok).
        f() -> ok.
        helper() -> ok.
        """);
      ErlangMacroLayer.Copy unusedCopy = ErlangMacroLayer.getCopy(unusedMacro, "test");
      assertNotNull(unusedCopy);
      assertNull(unusedCopy.copyFile);
      assertEmpty(ErlangMacroLayerBodySearch.resolveInMacroBody(leafAt(unusedMacro, "helper()")));
    }
    finally {
      Disposer.dispose(edt);
    }

    // Refused file (copy == null) -> returns empty
    Disposable small = Disposer.newDisposable();
    try {
      ErlangMacroLayerTables.setMaxCopyCharsForTests(10, small);
      ErlangFile refused = (ErlangFile)myFixture.addFileToProject("refused_body.erl", """
        -module(refused_body).
        -define(R, helper(), ok).
        f() -> ?R.
        helper() -> ok.
        """);
      assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(leafAt(refused, "helper()"))));
    }
    finally {
      Disposer.dispose(small);
    }
  }

  public void testResolveInHeaderMacroBodyAcrossMultipleIncluders() throws Exception {
    ErlangFile header = (ErlangFile)myFixture.addFileToProject("multi/h.hrl", """
      -define(H_CALL, target(), ok).
      """);
    ErlangFile u1 = (ErlangFile)myFixture.addFileToProject("multi/u1.erl", """
      -module(u1).
      -include("h.hrl").
      f() -> ?H_CALL.
      target() -> 1.
      """);
    ErlangFile u2 = (ErlangFile)myFixture.addFileToProject("multi/u2.erl", """
      -module(u2).
      -include("h.hrl").
      f() -> ?H_CALL.
      target() -> 2.
      """);

    // Pre-build copy for u1 only so u1 has a cachedCopy and u2 does not (exercises sort comparator both branches)
    assertNotNull(inBackground(() -> ErlangMacroLayer.getCopy(u1, "test")));
    assertNotNull(ErlangMacroLayer.cachedCopy(u1));
    assertNull(ErlangMacroLayer.cachedCopy(u2));

    List<PsiElement> targets = inBackground(() -> ErlangMacroLayerBodySearch.resolveInMacroBody(leafAt(header, "target()")));
    assertEquals(2, targets.size());
    Set<PsiElement> expected = Set.of(u1.getFunction("target", 0), u2.getFunction("target", 0));
    assertEquals(expected, Set.copyOf(targets));
  }

  public void testHeaderOrigin() {
    ErlangFile empty = (ErlangFile)myFixture.addFileToProject("ho/empty.hrl", "% no directives\n");
    assertNull(ErlangMacroLayerBodySearch.headerOrigin(empty, empty.getVirtualFile(), 0, "no"));

    ErlangFile h = (ErlangFile)myFixture.addFileToProject("ho/h.hrl", """
      % leading comment
      -define(A, first_tok).
      -define(B, second_tok).
      """);
    VirtualFile vf = h.getVirtualFile();
    int firstOffset = h.getText().indexOf("first_tok");
    int secondOffset = h.getText().indexOf("second_tok");

    // Offset before first directive -> null
    assertNull(ErlangMacroLayerBodySearch.headerOrigin(h, vf, 0, "%"));

    // Offset after last directive -> null
    assertNull(ErlangMacroLayerBodySearch.headerOrigin(h, vf, h.getTextLength() - 1, "\n"));

    // Matching token in first directive
    ErlangMacroExpander.HeaderTok tok1 = ErlangMacroLayerBodySearch.headerOrigin(h, vf, firstOffset, "first_tok");
    assertNotNull(tok1);
    assertSame(vf, tok1.header());
    assertEquals(0, tok1.directive());

    // Matching token in second directive (skips first directive whose end <= start)
    ErlangMacroExpander.HeaderTok tok2 = ErlangMacroLayerBodySearch.headerOrigin(h, vf, secondOffset, "second_tok");
    assertNotNull(tok2);
    assertSame(vf, tok2.header());
    assertEquals(1, tok2.directive());

    // Exact token offset but wrong text -> null
    assertNull(ErlangMacroLayerBodySearch.headerOrigin(h, vf, firstOffset, "wrong_text"));

    // Offset inside directive but on whitespace between tokens -> null
    int spaceInDirective = h.getText().indexOf(" first_tok");
    assertNull(ErlangMacroLayerBodySearch.headerOrigin(h, vf, spaceInDirective, " "));
  }

  public void testIncludersOfHeaderGuardsAndFilteringAndCacheAndCap() throws Exception {
    ErlangFile header = (ErlangFile)myFixture.addFileToProject("inc/h.hrl", "-define(CAP_MACRO, 1).\n");

    // Null header -> empty
    assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.includersOfHeader(null, "CAP_MACRO")));

    // Non-physical header (vf == null) -> empty
    PsiFile np = PsiFileFactory.getInstance(getProject())
      .createFileFromText("np2.hrl", ErlangFileType.HEADER, "-define(CAP_MACRO, 1).\n", 0, false);
    assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.includersOfHeader(np, "CAP_MACRO")));

    // Layer disabled -> empty
    Disposable off = Disposer.newDisposable();
    try {
      ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, off);
      assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.includersOfHeader(header, "CAP_MACRO")));
    }
    finally {
      Disposer.dispose(off);
    }

    // Dumb mode -> empty
    DumbModeTestUtils.runInDumbModeSynchronously(getProject(), () -> {
      try {
        assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.includersOfHeader(header, "CAP_MACRO")));
      }
      catch (Exception e) {
        throw new RuntimeException(e);
      }
    });

    // EDT disallowed -> empty
    assertEmpty(ErlangMacroLayerBodySearch.includersOfHeader(header, "CAP_MACRO"));

    // Add noise files mentioning CAP_MACRO in code: a non-Erlang file (.java) and an .erl file that does NOT include h.hrl
    myFixture.addFileToProject("inc/Other.java", "class CAP_MACRO {}");
    myFixture.addFileToProject("inc/unrelated.erl", """
      -module(unrelated).
      -define(CAP_MACRO, 0).
      f() -> ?CAP_MACRO.
      """);

    // Add one real includer
    ErlangFile inc1 = (ErlangFile)myFixture.addFileToProject("inc/inc1.erl", """
      -module(inc1).
      -include("h.hrl").
      f() -> ?CAP_MACRO.
      """);

    // EDT with EDT build allowed works
    Disposable edt = Disposer.newDisposable();
    try {
      ErlangMacroLayer.setEdtBuildForTests(true, edt);
      List<ErlangFile> edtResult = ErlangMacroLayerBodySearch.includersOfHeader(header, "CAP_MACRO");
      assertEquals(List.of(inc1), edtResult);
    }
    finally {
      Disposer.dispose(edt);
    }

    // Cache hit on second call with no PSI modification (INCLUDER_SEARCHES does not increment)
    int searchesBefore = ErlangMacroLayerBodySearch.INCLUDER_SEARCHES.get();
    List<ErlangFile> cachedResult = inBackground(() -> ErlangMacroLayerBodySearch.includersOfHeader(header, "CAP_MACRO"));
    assertEquals(List.of(inc1), cachedResult);
    assertEquals(searchesBefore, ErlangMacroLayerBodySearch.INCLUDER_SEARCHES.get());

    // PSI modification invalidates cache (INCLUDER_SEARCHES increments)
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      Document doc = PsiDocumentManager.getInstance(getProject()).getDocument(inc1);
      assertNotNull(doc);
      doc.insertString(doc.getTextLength(), "\n% edit\n");
      PsiDocumentManager.getInstance(getProject()).commitDocument(doc);
    });
    List<ErlangFile> refreshedResult = inBackground(() -> ErlangMacroLayerBodySearch.includersOfHeader(header, "CAP_MACRO"));
    assertEquals(List.of(inc1), refreshedResult);
    assertEquals(searchesBefore + 1, ErlangMacroLayerBodySearch.INCLUDER_SEARCHES.get());

    // Refused includer (t.refusal != null) is excluded
    Disposable small = Disposer.newDisposable();
    try {
      ErlangMacroLayerTables.setMaxCopyCharsForTests(20, small);
      // Force fresh PSI stamp so cache recomputes under small maxCopyChars
      ErlangFile bigHeader = (ErlangFile)myFixture.addFileToProject("inc/big.hrl", "-define(BIG_M, 1).\n");
      myFixture.addFileToProject("inc/big_inc.erl", """
        -module(big_inc).
        -include("big.hrl").
        f() -> ?BIG_M.
        """);
      assertEmpty(inBackground(() -> ErlangMacroLayerBodySearch.includersOfHeader(bigHeader, "BIG_M")));
    }
    finally {
      Disposer.dispose(small);
    }

    // More than MAX_BODY_USERS includers -> capped at MAX_BODY_USERS
    ErlangFile capHeader = (ErlangFile)myFixture.addFileToProject("cap/c.hrl", "-define(MANY_M, 1).\n");
    int total = ErlangMacroLayerBodySearch.MAX_BODY_USERS + 2;
    List<ErlangFile> created = new ArrayList<>();
    for (int i = 0; i < total; i++) {
      created.add((ErlangFile)myFixture.addFileToProject("cap/u" + i + ".erl",
                                                         "-module(u" + i + ").\n-include(\"c.hrl\").\nf() -> ?MANY_M.\n"));
    }
    List<ErlangFile> capped = inBackground(() -> ErlangMacroLayerBodySearch.includersOfHeader(capHeader, "MANY_M"));
    assertEquals(ErlangMacroLayerBodySearch.MAX_BODY_USERS, capped.size());
    assertTrue(created.containsAll(capped));
  }

  public void testIsReferenceThroughMacroUses() throws Exception {
    ErlangFile header = (ErlangFile)myFixture.addFileToProject("ref/h.hrl", """
      -define(DO_CALL, helper(), ok).
      """);
    ErlangFile u1 = (ErlangFile)myFixture.addFileToProject("ref/u1.erl", """
      -module(u1).
      -include("h.hrl").
      f() -> ?DO_CALL.
      helper() -> 1.
      other() -> 0.
      """);
    ErlangFile u2 = (ErlangFile)myFixture.addFileToProject("ref/u2.erl", """
      -module(u2).
      -include("h.hrl").
      f() -> ?DO_CALL.
      helper() -> 2.
      """);

    int helperOffset = header.getText().indexOf("helper()");
    PsiReference bodyRef = header.findReferenceAt(helperOffset);
    assertNotNull(bodyRef);

    ErlangFunction helper1 = u1.getFunction("helper", 0);
    ErlangFunction helper2 = u2.getFunction("helper", 0);
    ErlangFunction other = u1.getFunction("other", 0);
    assertNotNull(helper1);
    assertNotNull(helper2);
    assertNotNull(other);

    // Matches both includers' helper/0 (iterates past first element for the second)
    assertTrue(inBackground(() -> ErlangMacroLayerBodySearch.isReferenceThroughMacroUses(bodyRef, helper1)));
    assertTrue(inBackground(() -> ErlangMacroLayerBodySearch.isReferenceThroughMacroUses(bodyRef, helper2)));

    // Does not match an unrelated function (iterates through all resolved targets and returns false -> hits line 175)
    assertFalse(inBackground(() -> ErlangMacroLayerBodySearch.isReferenceThroughMacroUses(bodyRef, other)));

    // Layer disabled -> false
    Disposable off = Disposer.newDisposable();
    try {
      ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, off);
      assertFalse(inBackground(() -> ErlangMacroLayerBodySearch.isReferenceThroughMacroUses(bodyRef, helper1)));
    }
    finally {
      Disposer.dispose(off);
    }

    // Reference outside ErlangMacrosBody -> false
    int useOffset = u1.getText().indexOf("DO_CALL");
    PsiReference outsideRef = u1.findReferenceAt(useOffset);
    assertNotNull(outsideRef);
    assertFalse(inBackground(() -> ErlangMacroLayerBodySearch.isReferenceThroughMacroUses(outsideRef, helper1)));

    // Reference inside ErlangMacrosBody whose range points past EOF (leaf == null) -> false
    PsiReference outOfRangeRef = new PsiReferenceBase<>(bodyRef.getElement(), TextRange.from(10_000, 1)) {
      @Override
      public @Nullable PsiElement resolve() {
        return null;
      }
    };
    assertFalse(inBackground(() -> ErlangMacroLayerBodySearch.isReferenceThroughMacroUses(outOfRangeRef, helper1)));
  }
}
