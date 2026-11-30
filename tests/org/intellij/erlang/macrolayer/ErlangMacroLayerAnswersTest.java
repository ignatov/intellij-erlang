package org.intellij.erlang.macrolayer;

import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiReference;
import com.intellij.psi.PsiReferenceBase;
import com.intellij.psi.search.GlobalSearchScope;
import com.intellij.testFramework.LightProjectDescriptor;
import org.intellij.erlang.index.ErlangModuleIndex;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunctionReference;
import org.intellij.erlang.psi.ErlangRecordDefinition;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.List;

import static org.intellij.erlang.macrolayer.LayerTestSupport.*;

/** The answers of the layer when master's resolve finds nothing: the gates, the records named by a macro, remote calls. */
public class ErlangMacroLayerAnswersTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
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

  private static PsiReference referenceAt(PsiFile file, String marker) {
    int offset = file.getText().indexOf(marker);
    assertTrue(marker, offset >= 0);
    PsiReference ref = file.findReferenceAt(offset);
    assertNotNull(marker, ref);
    return ref;
  }

  public void testRecordNamedByMacro() throws Exception {
    ErlangFile file = (ErlangFile)myFixture.addFileToProject("rn.erl", """
      -module(rn).
      -export([f/0]).
      -define(A, alpha).
      -define(B, 'beta').
      -define(P(X), gamma).
      -define(T, {t}).
      -record(plain, {p}).
      -record(?A, {x}).
      -record(?B, {y}).
      -ifdef(NEVER).
      -record(?NOPE, {n}).
      -record(?P, {v}).
      -record(?T, {u}).
      -endif.
      f() -> {#alpha{}, #beta{}, #plain{}}.
      """);
    String found = inBackground(() -> {
      StringBuilder sb = new StringBuilder();
      for (String name : new String[]{"alpha", "beta", "'beta'", "gamma", "t", "{t}", "plain", "nope", "", "?A"}) {
        PsiElement r = ErlangMacroLayerAnswers.recordNamedByMacro(file, name);
        sb.append(name).append('=').append(r instanceof ErlangRecordDefinition d ? d.getText() : r).append('\n');
      }
      return sb.toString();
    });
    assertEquals("""
                   alpha=-record(?A, {x}).
                   beta=-record(?B, {y}).
                   'beta'=-record(?B, {y}).
                   gamma=null
                   t=null
                   {t}=null
                   plain=null
                   nope=null
                   =null
                   ?A=null
                   """, found);
  }

  public void testResolveOfRecordNamedByMacro() throws Exception {
    PsiFile file = myFixture.addFileToProject("rr.erl", """
      -module(rr).
      -export([f/0]).
      -define(A, alpha).
      -record(?A, {x}).
      f() -> #alpha{}.
      """);
    ErlangMacroLayer.Outcome o = new ErlangMacroLayer.Outcome();
    String found = inBackground(() -> {
      PsiElement r = ErlangMacroLayerAnswers.resolveFallback(referenceAt(file, "alpha{}"), o);
      return r == null ? null : r.getText();
    });
    assertEquals("-record(?A, {x}).", found);
    assertEquals("record-named-by-macro", o.value);
    assertEquals("rr.erl", o.file);
  }

  /** The form uses only a plain macro and no top-level form uses a macro: the copy has no answer for it. */
  public void testPlainFormAsksNoCopy() throws Exception {
    PsiFile file = myFixture.addFileToProject("pf.erl", """
      -module(pf).
      -export([f/0, g/0]).
      -define(A, a).
      -define(BIND(X), X = 1).
      f() -> {?A, h()}.
      g() -> ?BIND(X), h(X).
      h() -> ok.
      h(X) -> X.
      """);
    ErlangMacroLayer.Outcome o = new ErlangMacroLayer.Outcome();
    PsiElement found = inBackground(() -> ErlangMacroLayerAnswers.resolveFallback(referenceAt(file, "h()}"), o));
    assertNull(found);
    assertEquals("gate:plain-form", o.value);
  }

  /** On the UI thread a copy that is not built yet is not built: the function table and the resolve give no answer. */
  public void testNoCopyOnUiThread() throws Exception {
    PsiFile file = myFixture.addFileToProject("ft.erl", """
      -module(ft).
      -export([f/0, g/0, made/0]).
      -define(MAKE(N), N() -> made).
      -define(BIND(X), X = 1).
      ?MAKE(made).
      f() -> made().
      g() -> ?BIND(X), f(), X.
      """);
    assertNotNull(inBackground(() -> ErlangMacroLayer.table((ErlangFile)file)));
    assertNull(ErlangMacroLayerCopies.peekCopy(file));

    ErlangMacroLayer.Outcome table = new ErlangMacroLayer.Outcome();
    assertNull(ErlangMacroLayerAnswers.resolveFallback(referenceAt(file, "made()."), table));
    assertEquals("function-table:no-copy", table.value);

    ErlangMacroLayer.Outcome resolve = new ErlangMacroLayer.Outcome();
    assertNull(ErlangMacroLayerAnswers.resolveFallback(referenceAt(file, "f(), X"), resolve));
    assertEquals("asked:no-copy", resolve.value);

    ErlangMacroLayer.Outcome answered = new ErlangMacroLayer.Outcome();
    String made = inBackground(() -> {
      PsiElement r = ErlangMacroLayerAnswers.resolveFallback(referenceAt(file, "made()."), answered);
      return r == null ? null : r.getText();
    });
    assertEquals("function-table:answered", answered.value);
    assertEquals("made", made);
  }

  /** The reference at the same place in the copy: only the same kind of reference, only an occurrence the copy has. */
  public void testCorrespondingReference() throws Exception {
    PsiFile file = myFixture.addFileToProject("cr.erl", """
      -module(cr).
      -export([g/0]).
      -define(BIND(X), X = 1).
      g() -> ?BIND(X), h(X).
      h(X) -> X.
      """);
    String found = inBackground(() -> {
      ErlangMacroLayer.Copy copy = ErlangMacroLayer.getCopy(file);
      assertNotNull(copy);
      PsiReference ref = referenceAt(file, "h(X).");
      PsiReference same = ErlangMacroLayerAnswers.correspondingReference(copy, ref, 0);
      PsiReference beyond = ErlangMacroLayerAnswers.correspondingReference(copy, ref, 1);
      PsiReference other = ErlangMacroLayerAnswers.correspondingReference(
        copy, new PsiReferenceBase.Immediate<>(ref.getElement(), ref.getRangeInElement(), ref.getElement()), 0);
      return (same == null ? null : same.getElement().getText() + " in copy " + (same.getElement().getContainingFile().getUserData(ErlangMacroLayer.COPY_OF) == file)) +
             ", " + beyond + ", " + other;
    });
    assertEquals("h(X) in copy true, null, null", found);
  }

  /** The gates before the copy: a remote call (off by default), no table on the UI thread, a file over the cap, no macros. */
  public void testGatesBeforeTheCopy() throws Exception {
    ErlangMacroLayer.setMaxCopyCharsForTests(60, getTestRootDisposable());
    PsiFile remote = myFixture.addFileToProject("gr.erl", """
      -module(gr).
      -export([f/0]).
      -define(BIND(X), X = 1).
      f() -> ?BIND(X), lists:reverse(X).
      """);
    PsiFile refused = myFixture.addFileToProject("gx.erl", """
      -module(gx).
      -export([f/0]).
      -define(BIND(X), X = 1).
      f() -> ?BIND(X), h(X).
      h(X) -> X.
      """);
    PsiFile plain = myFixture.addFileToProject("gn.erl", """
      -module(gn).
      -export([f/0]).
      f() -> h().
      h() -> ok.
      """);
    ErlangMacroLayer.Outcome edt = new ErlangMacroLayer.Outcome();
    assertNull(ErlangMacroLayerAnswers.resolveFallback(referenceAt(refused, "h(X)"), edt));
    assertEquals("gate:no-table", edt.value);
    String marks = inBackground(() -> {
      StringBuilder sb = new StringBuilder();
      Object[][] cases = {{remote, "reverse(X)"}, {refused, "h(X)"}, {plain, "h()."}};
      for (Object[] c : cases) {
        ErlangMacroLayer.Outcome o = new ErlangMacroLayer.Outcome();
        PsiElement r = ErlangMacroLayerAnswers.resolveFallback(referenceAt((PsiFile)c[0], (String)c[1]), o);
        sb.append(o.file).append(' ').append(o.value).append(' ').append(r).append('\n');
      }
      return sb.toString();
    });
    assertEquals("""
                   gr.erl gate:remote-off null
                   gx.erl gate:refused null
                   gn.erl gate:no-names null
                   """, marks);
  }

  /** A remote call to a function that a macro makes in the other module: the table of that module's copy. */
  public void testRemoteFallback() throws Exception {
    myFixture.addFileToProject("rb.erl", """
      -module(rb).
      -export([made/0, plain/0]).
      -define(MAKE(N), N() -> made).
      ?MAKE(made).
      plain() -> ok.
      """);
    ErlangFile file = (ErlangFile)myFixture.addFileToProject("ra.erl", """
      -module(ra).
      -export([f/0]).
      f() -> {rb:made(), rb:other(), local()}.
      local() -> ok.
      """);
    String found = inBackground(() -> {
      StringBuilder sb = new StringBuilder();
      for (String marker : new String[]{"made()", "other()", "local()}"}) {
        PsiReference ref = referenceAt(file, marker);
        PsiElement r = ErlangMacroLayerAnswers.remoteFallback(file, ref.getElement(), (ErlangFunctionReference)ref);
        sb.append(marker).append('=').append(r == null ? null : r.getContainingFile().getVirtualFile().getPath() + ":" + r.getText()).append('\n');
      }
      return sb.toString();
    });
    assertEquals("""
                   made()=/src/rb.erl:made
                   other()=null
                   local()}=null
                   """, found);
  }

  /** A module of that name that has no copy (here over the copy cap) is skipped: the next file of the module answers. */
  public void testRemoteFallbackSkipsModuleWithoutCopy() throws Exception {
    ErlangMacroLayer.setMaxCopyCharsForTests(120, getTestRootDisposable());
    PsiFile refused = myFixture.addFileToProject("a/rb.erl", """
      -module(rb).
      -export([made/0]).
      -define(MAKE(N), N() -> made).
      %% this file is longer than the copy cap, so the layer refuses it and gives it no copy
      ?MAKE(made).
      """);
    myFixture.addFileToProject("b/rb.erl", """
      -module(rb).
      -export([made/0]).
      -define(MAKE(N), N() -> made).
      ?MAKE(made).
      """);
    ErlangFile file = (ErlangFile)myFixture.addFileToProject("ra.erl", """
      -module(ra).
      -export([f/0]).
      f() -> rb:made().
      """);
    String found = inBackground(() -> {
      List<ErlangFile> candidates = ErlangModuleIndex.getFilesByName(getProject(), "rb", GlobalSearchScope.allScope(getProject()));
      assertEquals(2, candidates.size());
      assertEquals("the file without a copy comes first", refused, candidates.get(0));
      assertNull(ErlangMacroLayer.getCopy(refused));
      PsiReference ref = referenceAt(file, "made()");
      PsiElement r = ErlangMacroLayerAnswers.remoteFallback(file, ref.getElement(), (ErlangFunctionReference)ref);
      return r == null ? null : r.getContainingFile().getVirtualFile().getPath() + ":" + r.getText();
    });
    assertEquals("/src/b/rb.erl:made", found);
  }
}
