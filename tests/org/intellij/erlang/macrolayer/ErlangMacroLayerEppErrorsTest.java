package org.intellij.erlang.macrolayer;

import com.intellij.openapi.util.text.StringUtil;
import com.intellij.psi.PsiFile;
import com.intellij.testFramework.LightProjectDescriptor;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.ArrayList;
import java.util.List;

import static org.intellij.erlang.macrolayer.LayerTestSupport.*;

/** Round 6 (next), item 5: epp's own errors that erlc reports and the plugin missed (MACRO-USE-REPORT.md 5.1, 5.3). */
public class ErlangMacroLayerEppErrorsTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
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

  private List<String> problems(String name, String text) throws Exception {
    PsiFile f = myFixture.addFileToProject("e/" + name, text);
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    myFixture.doHighlighting();
    return inBackgroundWithIndicator(() -> {
      List<String> r = new ArrayList<>();
      List<ErlangMacroLayerExpansionErrors.Problem> ps = ErlangMacroLayerExpansionErrors.problems((ErlangFile)f);
      // null: the pass gave no answer (no table or no copy); a negative case must not pass by that
      assertNotNull("the pass answered", ps);
      for (ErlangMacroLayerExpansionErrors.Problem p : ps) {
        r.add((StringUtil.offsetToLineNumber(text, p.range().getStartOffset()) + 1) + ":" + p.range().substring(text) + " " + p.message());
      }
      return r;
    });
  }

  /** k39: erlc "circular macro 'A'" on the use (c5.erl:5:9). */
  public void testCircularMacro() throws Exception {
    assertEquals(List.of("5:?A The expansion of ?A is not valid Erlang: circular macro 'A'"),
                 problems("c5.erl", "-module(c5).\n-export([f/0]).\n-define(A, ?B).\n-define(B, ?A).\nf() -> ?A.\n"));
  }

  /** #1920: erlc "illegal macro call '?'?''" on the use of a body with ??a (a1.erl:5:9); the form is not expanded. */
  public void testIllegalMacroCall() throws Exception {
    assertEquals(List.of("5:?S The expansion of ?S is not valid Erlang: illegal macro call '?'?''"),
                 problems("a1.erl", "-module(a1).\n-export([f/0]).\n-define(a, 1).\n-define(S, ??a).\nf() -> ?S.\n"));
  }

  /** #1920: the same with another, valid use before it in the form, and through a nested macro. */
  public void testIllegalMacroCallAfterAValidUse() throws Exception {
    assertEquals(List.of("5:?S The expansion of ?S is not valid Erlang: illegal macro call '?'?''",
                         "6:?T The expansion of ?T is not valid Erlang: illegal macro call '?'?''"),
                 problems("a2.erl", "-module(a2).\n-export([f/0, g/0]).\n-define(S, ??a).\n-define(K, 1). -define(T, ?S).\n" +
                                    "f() -> ?K + ?S.\ng() -> ?T.\n"));
  }

  private static final String IFDEF_G = "-ifdef(X).\n-define(G(A), ??A).\n-else.\n-define(G(A), ok).\n-endif.\n";

  /** #1920: ?S in the argument of ?G, defined only under -ifdef: erlc compiles c31.erl with and without -DX. */
  public void testIllegalMacroCallInArgumentOfAnUnchosenMacroIsNoError() throws Exception {
    assertEquals(List.of(), problems("c31.erl", "-module(c31).\n-export([f/0]).\n" + IFDEF_G + "-define(S, ??a).\nf() -> ?G(?S).\n"));
  }

  /** #1920: the same through a macro body, with ??a and with ?S in the argument of ?G: erlc compiles both. */
  public void testIllegalMacroCallInBodyArgumentOfAnUnchosenMacroIsNoError() throws Exception {
    assertEquals(List.of(), problems("c32.erl", "-module(c32).\n-export([f/0, g/0]).\n" + IFDEF_G + "-define(S, ??a).\n" +
                                                "-define(W, ?G(??a)).\n-define(V, ?G(?S)).\nf() -> ?W.\ng() -> ?V.\n"));
  }

  /** #1920: ?S in the argument of a macro that is substituted is still epp's illegal macro call. */
  public void testIllegalMacroCallInArgumentOfAChosenMacro() throws Exception {
    assertEquals(List.of("5:?E The expansion of ?E is not valid Erlang: illegal macro call '?'?''"),
                 problems("c33.erl", "-module(c33).\n-export([f/0]).\n-define(S, ??a).\n-define(E(X), X).\nf() -> ?E(?S).\n"));
  }

  /** 5.2: a map field macro used outside a map (erlc mq.erl:5:21 "syntax error before: '=>'"). */
  public void testMapAssociationOutsideAMap() throws Exception {
    List<String> p = problems("mq.erl", "-module(mq).\n-export([f/1]).\n-define(A, a => 1).\n-define(ID(Y), Y).\nf(X) -> _ = X, ?ID(?A).\n");
    assertEquals(List.of("5:?ID(?A) The expansion of ?ID is not valid Erlang: syntax error before: '=>'"), p);
  }

  /** The same macro inside a map and a map update: erlc compiles it (mp.erl). */
  public void testMapAssociationInsideAMapIsNoError() throws Exception {
    assertEquals(List.of(), problems("mp.erl", "-module(mp).\n-export([f/1, g/1]).\n-define(A, a => 1).\n-define(ID(Y), Y).\n" +
                                               "f(X) -> {X, #{?A}}.\ng(M) -> M#{?ID(?A)}.\n"));
  }

  /** A circular macro that is never used: erlc compiles the file. */
  public void testUnusedCircularMacroIsNoError() throws Exception {
    assertEquals(List.of(), problems("c5b.erl", "-module(c5b).\n-export([f/0]).\n-define(A, ?A + 1).\nf() -> ok.\n"));
  }
}
