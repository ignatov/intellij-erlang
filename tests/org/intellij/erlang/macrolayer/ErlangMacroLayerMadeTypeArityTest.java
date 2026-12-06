package org.intellij.erlang.macrolayer;

import com.intellij.openapi.projectRoots.Sdk;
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
}
