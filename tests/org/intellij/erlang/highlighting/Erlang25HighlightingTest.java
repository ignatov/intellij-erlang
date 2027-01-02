/*
 * Copyright 2012-2015 Sergey Ignatov
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 * http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.intellij.erlang.highlighting;

import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.psi.PsiFile;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import org.intellij.erlang.inspection.ErlangIllegalGuardInspection;
import org.intellij.erlang.inspection.ErlangIllegalPatternInspection;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiPolyVariantReference;
import com.intellij.psi.PsiReference;
import com.intellij.usageView.UsageInfo;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangMacros;
import org.intellij.erlang.psi.ErlangMacrosDefinition;
import org.intellij.erlang.psi.impl.ErlangBareMacroReference;
import org.intellij.erlang.macrolayer.ErlangMacroLayer;
import java.util.List;
import java.util.Collection;
import java.util.Arrays;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;

public class Erlang25HighlightingTest extends ErlangHighlightingTestBase {
  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return new DefaultLightProjectDescriptor() {
      @Override
      public Sdk getSdk() {
        return ErlangSdkType.createMockSdk("testData/mockSdk-R25/", ErlangSdkRelease.V_25_0);
      }
    };
  }

  public void testErlang25SyntaxNoError() {
    enableErlang25SyntaxInspection();
    doTest();
  }

  // issue 1664
  public void testMaybeInCallArgument() {
    doTest();
  }

  public void testMaybeInCallArgumentNested() {
    doTest();
  }

  public void testDeeplyNestedMaybeParsesWithoutBacktracking() {
    int depth = 20;
    String text = "f() -> " + "maybe ".repeat(depth) + "ok" + " end".repeat(depth) + ".\n";
    long start = System.nanoTime();
    PsiFile file = myFixture.configureByText("nested.erl", text);
    boolean hasErrors = PsiTreeUtil.hasErrorElements(file);
    long millis = (System.nanoTime() - start) / 1_000_000;
    assertFalse("PsiFile contains error elements", hasErrors);
    assertTrue("Parsing took " + millis + " ms", millis < 5000);
  }

  public void testControlEscapeAnyCharOtp25() {
    doTest();
  }

  public void testSigilControlEscapeBadNameOtp25() {
    doTest();
  }

  public void testIoFormatMapOrderModifiersBefore26() {
    myFixture.addFileToProject("io.erl", "-module(io).\n-export([format/2]).\nformat(_, _) -> ok.\n");
    doTest();
  }

  public void testUnresolvedMacrosFeature() {
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 1596
  public void testUnresolvedMacrosFeatureQuoted() {
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 1596
  public void testUnresolvedMacrosFeatureQuotedArity() {
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 1596
  public void testUnresolvedMacrosFeatureQuotedOwnDefine() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  public void testUnresolvedMacrosFeatureArity() {
    enableUnresolvedMacroInspection();
    doTest();
  }

  public void testUnresolvedMacrosFeatureArityLayerOff() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureArity.erl");
  }

  public void testUnresolvedMacrosFeatureBare() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  public void testUnresolvedMacrosFeatureOwnDefine() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  public void testUnresolvedMacrosFeatureOwnDefineLayerOff() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureOwnDefine.erl");
  }

  // issue 1565
  public void testUnresolvedMacrosFeatureOwnDefineParens() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2093: on OTP 25+ the predefined FEATURE_ENABLED is defined, so the -ifndef branch is never taken
  public void testUnresolvedMacrosFeatureOwnDefineIfndef() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2093
  public void testUnresolvedMacrosFeatureOwnDefineIfndefNoParens() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2093: after an -undef the -ifndef branch is taken
  public void testUnresolvedMacrosFeatureOwnDefineIfndefUndef() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2093: the -ifdef branch is always taken
  public void testUnresolvedMacrosFeatureOwnDefineIfdef() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2093: the -else branch of the -ifndef is always taken
  public void testUnresolvedMacrosFeatureOwnDefineIfndefElse() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2093: an -undef after the use does not decide the -ifndef before it
  public void testUnresolvedMacrosFeatureOwnDefineIfndefUndefAfter() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2093: the -elif branch of an -ifdef of the name is never taken
  public void testUnresolvedMacrosFeatureOwnDefineIfdefElif() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2093: a nested -if/-elif inside the -ifndef ends with it
  public void testUnresolvedMacrosFeatureOwnDefineIfndefNestedIf() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 1565
  public void testUnresolvedMacrosFeatureOwnDefineBefore() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 1565
  public void testUnresolvedMacrosFeatureOwnDefineArity() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2090: epp checks the arity of a use in an -if condition, which is not inside the branch it guards
  public void testUnresolvedMacrosFeatureOwnDefineArityInIfCondition() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2090: the same for an ordinary macro
  public void testUnresolvedMacrosArityInIfCondition() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2090: epp may skip an -elif condition, or an -if condition inside a skipped branch (erlc compiles the file)
  public void testUnresolvedMacrosArityInSkippedIfCondition() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 1565
  public void testUnresolvedMacrosFeatureOwnDefineArityLayerOff() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\n-define(FEATURE_ENABLED, true).\nf() -> ?FEATURE_ENABLED().\n");
    myFixture.checkHighlighting(true, false, false);
  }

  // issue 1565
  public void testUnresolvedMacrosFeatureOwnDefineBare() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 1565: -undef removes the predefined definition too
  public void testUnresolvedMacrosFeatureOwnDefineUndef() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2085: an -undef after the use does not remove the predefined definition at the use
  public void testUnresolvedMacrosFeatureOwnDefineUndefAfter() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2085: an -undef in a header included after the use does not remove the predefined definition at the use
  public void testUnresolvedMacrosFeatureOwnDefineUndefInHeaderIncludedAfter() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    myFixture.addFileToProject("u.hrl", "-undef(FEATURE_ENABLED).\n");
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0, true/0]).\n-define(FEATURE_ENABLED, true).\nf() -> " +
                                       "<error descr=\"Argument mismatch for macro '?FEATURE_ENABLED'\">?FEATURE_ENABLED</error>().\n" +
                                       "true() -> ok.\n-include(\"u.hrl\").\n");
    myFixture.checkHighlighting(true, false, false);
  }

  // issue 2085: an -undef before the use inside a conditional may remove the predefined definition
  public void testUnresolvedMacrosFeatureOwnDefineConditionalUndefBefore() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0, true/2]).\n-ifdef(X).\n-undef(FEATURE_ENABLED).\n-endif.\n" +
                                       "-define(FEATURE_ENABLED, true).\nf() -> ?FEATURE_ENABLED(a, b).\ntrue(_, _) -> ok.\n");
    myFixture.checkHighlighting(true, false, false);
  }

  // issue 1565
  public void testUnresolvedMacrosFeatureOwnDefineUndefInHeader() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    myFixture.addFileToProject("u.hrl", "-undef(FEATURE_ENABLED).\n-define(FEATURE_ENABLED, true).\n");
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0, true/0]).\n-include(\"u.hrl\").\nf() -> ?FEATURE_ENABLED().\ntrue() -> ok.\n");
    myFixture.checkHighlighting(true, false, false);
  }

  // issue 2047: the -undef of the header is inside a conditional, so epp may keep the predefined definition
  public void testUnresolvedMacrosFeatureOwnDefineConditionalUndefInHeader() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureOwnDefineConditionalUndefInHeader.erl", "UnresolvedMacrosFeatureOwnDefineConditionalUndefInHeader.hrl");
  }

  // issue 2047
  public void testUnresolvedMacrosFeatureOwnDefineConditionalUndefInNestedHeader() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    myFixture.addFileToProject("v.hrl", "-ifndef(X).\n-undef(FEATURE_AVAILABLE).\n-endif.\n");
    myFixture.addFileToProject("u.hrl", "-include(\"v.hrl\").\n");
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\n-include(\"u.hrl\").\n" +
                                       "-define(FEATURE_AVAILABLE(A, B), {A, B}).\nf() -> ?FEATURE_AVAILABLE(maybe_expr).\n");
    myFixture.checkHighlighting(true, false, false);
  }

  // issue 2047
  public void testUnresolvedMacrosFeatureOwnDefineUndefInConditionalIncludeOfHeader() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    myFixture.addFileToProject("v.hrl", "-undef(FEATURE_ENABLED).\n");
    myFixture.addFileToProject("u.hrl", "-if(?OTP_RELEASE >= 27).\n-include(\"v.hrl\").\n-endif.\n");
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\n-include(\"u.hrl\").\n" +
                                       "-define(FEATURE_ENABLED(A, B), {A, B}).\nf() -> ?FEATURE_ENABLED(maybe_expr).\n");
    myFixture.checkHighlighting(true, false, false);
  }

  // issue 2047: an -undef outside every conditional of the include chain still removes the predefined definition
  public void testUnresolvedMacrosFeatureOwnDefineUndefInNestedHeader() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    myFixture.addFileToProject("v.hrl", "-undef(FEATURE_ENABLED).\n");
    myFixture.addFileToProject("u.hrl", "-include(\"v.hrl\").\n");
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\n-include(\"u.hrl\").\n" +
                                       "-define(FEATURE_ENABLED(A, B), {A, B}).\nf() -> " +
                                       "<error descr=\"Argument mismatch for macro '?FEATURE_ENABLED': no definition takes 1 argument\">" +
                                       "?FEATURE_ENABLED</error>(maybe_expr).\n");
    myFixture.checkHighlighting(true, false, false);
  }

  // issue 2047: a header first reached through a conditional include and then included directly still undefines the name
  public void testUnresolvedMacrosFeatureUndefInHeaderIncludedAgainAfterConditionalInclude() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    myFixture.addFileToProject("c.hrl", "-undef(FEATURE_ENABLED).\n");
    myFixture.addFileToProject("u.hrl", "-ifdef(X).\n-include(\"c.hrl\").\n-endif.\n");
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\n-include(\"u.hrl\").\n-include(\"c.hrl\").\nf() -> " +
                                       "<error descr=\"Unresolved macros '?FEATURE_ENABLED'\">?FEATURE_ENABLED</error>(maybe_expr).\n");
    myFixture.checkHighlighting(true, false, false);
  }

  // issue 2047
  public void testUnresolvedMacrosFeatureOwnDefineUndefInHeaderIncludedAgainAfterConditionalInclude() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    myFixture.addFileToProject("c.hrl", "-undef(FEATURE_ENABLED).\n");
    myFixture.addFileToProject("u.hrl", "-ifdef(X).\n-include(\"c.hrl\").\n-endif.\n");
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\n-include(\"u.hrl\").\n-include(\"c.hrl\").\n" +
                                       "-define(FEATURE_ENABLED(A, B), {A, B}).\nf() -> " +
                                       "<error descr=\"Argument mismatch for macro '?FEATURE_ENABLED': no definition takes 1 argument\">" +
                                       "?FEATURE_ENABLED</error>(maybe_expr).\n");
    myFixture.checkHighlighting(true, false, false);
  }

  // issue 1565
  public void testUnresolvedMacrosFeatureOwnDefineUndefInIncludeLib() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    myFixture.addFileToProject("app/include/u.hrl", "-undef(FEATURE_ENABLED).\n-define(FEATURE_ENABLED, true).\n");
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0, true/0]).\n-include_lib(\"app/include/u.hrl\").\nf() -> ?FEATURE_ENABLED().\ntrue() -> ok.\n");
    myFixture.checkHighlighting(true, false, false);
  }

  // issue 1565: a module that includes the header may undefine the name
  public void testUnresolvedMacrosFeatureOwnDefineHeader() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    myFixture.addFileToProject("a.erl", "-module(a).\n-export([f/0, true/0]).\n-undef(FEATURE_ENABLED).\n-include(\"UnresolvedMacrosFeatureOwnDefineHeader.hrl\").\ntrue() -> ok.\n");
    myFixture.configureByFile("UnresolvedMacrosFeatureOwnDefineHeader.hrl");
    myFixture.checkHighlighting(true, false, false);
  }

  // issue 1565: in a header, a use that matches neither an own definition nor the predefined one
  public void testUnresolvedMacrosFeatureOwnDefineHeaderParams() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    myFixture.configureByFile("UnresolvedMacrosFeatureOwnDefineHeaderParams.hrl");
    myFixture.checkHighlighting(true, false, false);
  }

  // issue 1565: epp checks a -define body only where the macro is expanded
  public void testUnresolvedMacrosFeatureOwnDefineInDefineBody() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2050: the -undef comes after every expansion of the body, so the predefined ?FEATURE_ENABLED(F) is still there
  public void testUnresolvedMacrosFeatureOwnDefineInDefineBodyUndefAfter() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2050: the -undef comes before every expansion of the body, so the predefined ?FEATURE_ENABLED(F) is gone
  public void testUnresolvedMacrosFeatureOwnDefineInDefineBodyUndefBefore() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2050: the body is expanded after the -undef, where the predefined ?FEATURE_ENABLED(F) is gone
  public void testUnresolvedMacrosFeatureOwnDefineInDefineBodyUndefThenUse() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2050: the body is expanded before and after the -undef, where the predefined ?FEATURE_ENABLED(F) is gone
  public void testUnresolvedMacrosFeatureOwnDefineInDefineBodyUseUndefUse() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2050: the body is expanded after the -undef through another macro, where the predefined ?FEATURE_ENABLED(F) is gone
  public void testUnresolvedMacrosFeatureOwnDefineInDefineBodyUseThroughMacro() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2050: a macro that uses the body is never used after the -undef
  public void testUnresolvedMacrosFeatureOwnDefineInDefineBodyUnusedMacro() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2050: the only expansion after the -undef is in a conditional, so the error is not certain
  public void testUnresolvedMacrosFeatureOwnDefineInDefineBodyUseInConditional() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 1564
  public void testUnresolvedMacrosFeatureOwnDefineOneArgument() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  public void testUnresolvedMacrosFeatureOwnDefineOneArgumentLayerOff() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureOwnDefineOneArgument.erl");
  }

  public void testUnresolvedMacrosFeatureHeaderDefine() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureHeaderDefine.erl", "UnresolvedMacrosFeatureHeaderDefine.hrl");
  }

  public void testUnresolvedMacrosFeatureUndefOwnDefine() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 1597: erlc says "undefined macro 'FEATURE_ENABLED/1'"
  public void testUnresolvedMacrosFeatureUndefNoDefine() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  public void testUnresolvedMacrosFeatureUndefNoDefineCases() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2174: erlc says "undefined macro 'FEATURE_ENABLED/1'" at the use of ?B
  public void testUnresolvedMacrosFeatureUndefNoDefineInDefineBody() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2174: only bodies of macros used later outside conditionals, also through another body; any arity, ?MODULE
  public void testUnresolvedMacrosFeatureUndefNoDefineInDefineBodyCases() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2174: a use counts only when it expands that body: not after an -undef of its macro, not an overload of another arity
  public void testUnresolvedMacrosFeatureUndefNoDefineInDefineBodyRedefined() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2174: only a use after the -undef counts, and not one in the arguments of another macro
  public void testUnresolvedMacrosFeatureUndefNoDefineInDefineBodyExpandedBefore() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  public void testUnresolvedMacrosFeatureUndefNoDefineConditional() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  public void testUnresolvedMacrosFeatureUndefNoDefineHeader() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureUndefNoDefineHeader.erl", "UnresolvedMacrosFeatureUndefNoDefineHeader.hrl");
  }

  public void testUnresolvedMacrosFeatureUndefNoDefineNestedHeader() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureUndefNoDefineNestedHeader.erl", "UnresolvedMacrosFeatureUndefNoDefineNestedHeader.hrl",
           "UnresolvedMacrosFeatureUndefNoDefineHeader.hrl");
  }

  public void testUnresolvedMacrosFeatureUndefNoDefineHeaderConditional() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureUndefNoDefineHeaderConditional.erl", "UnresolvedMacrosFeatureUndefNoDefineHeaderConditional.hrl");
  }

  public void testUnresolvedMacrosFeatureUndefNoDefineHeaderConditionalInclude() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureUndefNoDefineHeaderConditionalInclude.erl",
           "UnresolvedMacrosFeatureUndefNoDefineHeaderConditionalInclude.hrl", "UnresolvedMacrosFeatureUndefNoDefineHeader.hrl");
  }

  // #2171: the -undef is inside an include guard, which is always taken on the first include
  public void testUnresolvedMacrosFeatureUndefHeaderIncludeGuard() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureUndefHeaderIncludeGuard.erl", "UnresolvedMacrosFeatureUndefHeaderIncludeGuard.hrl");
  }

  public void testUnresolvedMacrosFeatureUndefHeaderIncludeGuardNested() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureUndefHeaderIncludeGuardNested.erl", "UnresolvedMacrosFeatureUndefHeaderIncludeGuardNested.hrl",
           "UnresolvedMacrosFeatureUndefNoDefineHeader.hrl");
  }

  // the module defines the guard macro before the include, so epp skips the guarded -undef
  public void testUnresolvedMacrosFeatureUndefHeaderIncludeGuardDefined() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureUndefHeaderIncludeGuardDefined.erl", "UnresolvedMacrosFeatureUndefHeaderIncludeGuardDefined.hrl");
  }

  public void testUnresolvedMacrosFeatureUndefHeaderIncludeGuardElse() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureUndefHeaderIncludeGuardElse.erl", "UnresolvedMacrosFeatureUndefHeaderIncludeGuardElse.hrl");
  }

  public void testUnresolvedMacrosFeatureUndefHeaderIncludeGuardConditional() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureUndefHeaderIncludeGuardConditional.erl",
           "UnresolvedMacrosFeatureUndefHeaderIncludeGuardConditional.hrl");
  }

  public void testUnresolvedMacrosFeatureUndefHeaderIncludeGuardAfterEndif() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureUndefHeaderIncludeGuardAfterEndif.erl",
           "UnresolvedMacrosFeatureUndefHeaderIncludeGuardAfterEndif.hrl");
  }

  // with the macro layer off, epp's checks of feature macros after an -undef are not made
  public void testUnresolvedMacrosFeatureUndefNoDefineOff() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  public void testUnresolvedMacrosFeatureHeaderUndef() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureHeaderUndef.erl", "UnresolvedMacrosFeatureHeaderUndef.hrl");
  }

  public void testUnresolvedMacrosFeatureConditionalThenUndef() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  public void testUnresolvedMacrosFeatureConditionalUndef() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  public void testUnresolvedMacrosFeatureNestedHeaderUndef() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest("UnresolvedMacrosFeatureNestedHeaderUndef.erl", "UnresolvedMacrosFeatureNestedHeaderUndef.hrl", "UnresolvedMacrosFeatureNestedHeaderUndef2.hrl");
  }

  // issue 2051: predefined ?FEATURE_ENABLED(F) and ?FEATURE_AVAILABLE(F) must not resolve to an own -define of another arity
  public void testFeatureMacroOneArgumentGoesToNoOwnDefinitionOfOtherArity() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    ErlangFile file = (ErlangFile) myFixture.configureByText(
      "a.erl",
      "-module(a).\n" +
      "-export([f/0, g/0, h/0]).\n" +
      "-define(FEATURE_ENABLED(A, B), {A, B}).\n" +
      "-define(FEATURE_AVAILABLE, true).\n" +
      "f() -> {?FEATURE_ENABLED(maybe_expr), ?FEATURE_ENABLED(a, b)}.\n" +
      "g() -> {?FEATURE_AVAILABLE(maybe_expr), ?FEATURE_AVAILABLE}.\n" +
      "h() -> is_boolean ?FEATURE_ENABLED(maybe_expr).\n");
    List<ErlangMacros> uses = List.copyOf(PsiTreeUtil.findChildrenOfType(file, ErlangMacros.class));
    assertEquals(4, uses.size());
    // ?FEATURE_ENABLED(maybe_expr): served by predefined macro, no target
    PsiReference enabledOne = uses.get(0).getReference();
    assertNotNull(enabledOne);
    assertNull(enabledOne.resolve());
    assertEquals(0, ((PsiPolyVariantReference) enabledOne).multiResolve(false).length);
    // ?FEATURE_ENABLED(a, b): resolves to own 2-arity definition
    PsiReference enabledTwo = uses.get(1).getReference();
    assertNotNull(enabledTwo);
    assertInstanceOf(enabledTwo.resolve(), ErlangMacrosDefinition.class);
    // ?FEATURE_AVAILABLE(maybe_expr): served by predefined macro, not own parameterless -define
    PsiReference availOne = uses.get(2).getReference();
    assertNotNull(availOne);
    assertNull(availOne.resolve());
    assertEquals(0, ((PsiPolyVariantReference) availOne).multiResolve(false).length);
    // ?FEATURE_AVAILABLE: resolves to own parameterless definition
    PsiReference availZero = uses.get(3).getReference();
    assertNotNull(availZero);
    assertInstanceOf(availZero.resolve(), ErlangMacrosDefinition.class);
    // bare-token ?FEATURE_ENABLED(maybe_expr): also no target
    PsiReference[] bareRefs = PsiTreeUtil.findChildrenOfType(file, PsiElement.class).stream()
      .flatMap(e -> Arrays.stream(ErlangBareMacroReference.find(e)))
      .toArray(PsiReference[]::new);
    assertEquals(1, bareRefs.length);
    assertNull(bareRefs[0].resolve());
    assertEquals(0, ((PsiPolyVariantReference) bareRefs[0]).multiResolve(false).length);
  }

  // issue 2051: find usages of an own -define of another arity must not include predefined ?FEATURE_ENABLED(F) / ?FEATURE_AVAILABLE(F)
  public void testFeatureMacroOneArgumentIsNoUsageOfOwnDefinitionOfOtherArity() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    ErlangFile file = (ErlangFile) myFixture.configureByText(
      "a.erl",
      "-module(a).\n" +
      "-export([f/0, g/0]).\n" +
      "-define(FEATURE_ENABLED(A, B), {A, B}).\n" +
      "-define(FEATURE_AVAILABLE, true).\n" +
      "f() -> {?FEATURE_ENABLED(maybe_expr), ?FEATURE_ENABLED(a, b)}.\n" +
      "g() -> {?FEATURE_AVAILABLE(maybe_expr), ?FEATURE_AVAILABLE}.\n");
    List<ErlangMacrosDefinition> defs = file.getMacroses();
    assertEquals(2, defs.size());
    Collection<UsageInfo> enabledUsages = myFixture.findUsages(defs.get(0));
    assertEquals(1, enabledUsages.size());
    assertTrue(enabledUsages.iterator().next().getElement().getParent().getParent().getText().contains("a, b"));
    Collection<UsageInfo> availUsages = myFixture.findUsages(defs.get(1));
    assertEquals(1, availUsages.size());
    assertFalse(availUsages.iterator().next().getElement().getParent().getText().contains("maybe_expr"));
  }

  // issue 2051: after -undef(FEATURE_ENABLED), the predefined macro is gone so own parameterless -define matches
  public void testFeatureMacroOneArgumentAfterUndefResolvesToOwnDefine() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    ErlangFile file = (ErlangFile) myFixture.configureByText(
      "a.erl",
      "-module(a).\n" +
      "-export([f/0, true/1]).\n" +
      "-undef(FEATURE_ENABLED).\n" +
      "-define(FEATURE_ENABLED, true).\n" +
      "f() -> ?FEATURE_ENABLED(maybe_expr).\n" +
      "true(_) -> ok.\n");
    ErlangMacros use = PsiTreeUtil.findChildOfType(file, ErlangMacros.class);
    assertNotNull(use);
    PsiReference ref = use.getReference();
    assertNotNull(ref);
    assertEquals(file.getMacroses().get(0), ref.resolve());
  }

  // issue 1506
  public void testIllegalGuardCeilFloorMinMaxR25() {
    myFixture.configureByFile("IllegalGuardCeilFloorMinMaxR25.erl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalPatternSizeGuardBifsR25() {
    myFixture.configureByFile("IllegalPatternSizeGuardBifsR25.erl");
    myFixture.enableInspections(ErlangIllegalPatternInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }
}
