package org.intellij.erlang.macrolayer;

import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiReference;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

/** Issue 2023: a use of a type that a macro makes resolves only to a type of the same arity. */
public class ErlangMacroLayerMadeTypeArityTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return new DefaultLightProjectDescriptor() {
      @Override
      public Sdk getSdk() {
        return ErlangSdkType.createMockSdk("testData/mockSdk-R29/", ErlangSdkRelease.V_29_0);
      }
    };
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    ErlangMacroLayer.setEdtBuildForTests(true, getTestRootDisposable());
    setUpProjectSdk();
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
  }

  private static PsiReference refAt(PsiFile file, int offset) {
    PsiReference ref = file.findReferenceAt(offset);
    assertNotNull("reference at " + offset, ref);
    return ref;
  }

  // erlc: m.erl:5:14: type foo(_) undefined
  public void testMadeTypeOfOtherArityDoesNotResolve() {
    PsiFile file = myFixture.configureByText("m.erl", """
      -module(m).
      -export_type([t/0, u/0]).
      -define(DEF(N), -type N() :: []).
      ?DEF(foo).
      -type t() :: foo(a).
      -type u() :: foo().
      """);
    String text = file.getText();
    int wrong = text.indexOf("foo(a)");
    int right = text.indexOf("foo()", text.indexOf("-type u() :: "));

    assertNotNull("foo() in u() resolves to the type foo/0 made by ?DEF(foo)", refAt(file, right + 1).resolve());
    assertNull("foo(a) in t() has no type foo/1 to resolve to", refAt(file, wrong + 1).resolve());
  }

  private static PsiElement resolveAt(PsiFile file, String marker) {
    int bar = marker.indexOf('|');
    String m = marker.substring(0, bar) + marker.substring(bar + 1);
    int at = file.getText().indexOf(m);
    assertTrue("no " + m, at >= 0);
    return refAt(file, at + bar).resolve();
  }

  private static int lineOf(PsiFile file, PsiElement e) {
    assertNotNull(e);
    return StringUtil.offsetToLineNumber(file.getText(), e.getTextRange().getStartOffset()) + 1;
  }

  // erlc compiles it: each use means the type of its own arity
  public void testNameMadeAtTwoAritiesResolvesByArity() {
    PsiFile file = myFixture.configureByText("m.erl", """
      -module(m).
      -export_type([t/0, u/0]).
      -define(DEF0(N), -type N() :: []).
      -define(DEF1(N), -type N(X) :: [X]).
      ?DEF0(foo).
      ?DEF1(foo).
      -type t() :: foo(a).
      -type u() :: foo().
      """);
    assertEquals(6, lineOf(file, resolveAt(file, "t() :: f|oo(a)")));
    assertEquals(5, lineOf(file, resolveAt(file, "u() :: f|oo()")));
  }

  // erlc: m.erl:2:2: type foo/1 undefined
  public void testExportTypeOfOtherArityDoesNotResolve() {
    PsiFile file = myFixture.configureByText("m.erl", """
      -module(m).
      -export_type([foo/1, foo/0]).
      -define(DEF(N), -type N() :: []).
      ?DEF(foo).
      """);
    assertNull(resolveAt(file, "[f|oo/1"));
    assertEquals(4, lineOf(file, resolveAt(file, ", f|oo/0")));
  }

  // erlc compiles it: the source defines foo/1, the macro makes foo/0
  public void testMadeTypeBesideSourceTypeOfOtherArity() {
    PsiFile file = myFixture.configureByText("m.erl", """
      -module(m).
      -export_type([t/0, u/0]).
      -define(DEF(N), -type N() :: []).
      ?DEF(foo).
      -type foo(X) :: [X].
      -type t() :: foo(a).
      -type u() :: foo().
      """);
    assertEquals(5, lineOf(file, resolveAt(file, "t() :: f|oo(a)")));
    assertEquals(4, lineOf(file, resolveAt(file, "u() :: f|oo()")));
  }
}
