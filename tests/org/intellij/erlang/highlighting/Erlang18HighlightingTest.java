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
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import com.intellij.psi.PsiReference;
import com.intellij.psi.util.PsiTreeUtil;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangMacros;
import org.intellij.erlang.macrolayer.ErlangMacroLayer;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;

public class Erlang18HighlightingTest extends ErlangHighlightingTestBase {
  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return new DefaultLightProjectDescriptor() {
      @Override
      public Sdk getSdk() {
        return ErlangSdkType.createMockSdk("testData/mockSdk-R18/", ErlangSdkRelease.V_18_0);
      }
    };
  }

  public void testErlang18SyntaxNoError() {
    enableErlang18SyntaxInspection();
    doTest();
  }

  // issue 1565: OTP 24 and older have no predefined FEATURE_ENABLED, so the own -define matches any use
  public void testUnresolvedMacrosFeatureOwnDefineBefore25() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2053: OTP 24 and older have no predefined FEATURE_ENABLED(F), so an own 1-arity -define is no redefinition
  public void testUnresolvedMacrosFeatureOwnDefineOneArityBefore25() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2093: OTP 24 and older have no predefined FEATURE_ENABLED, so the -ifndef branch is taken
  public void testUnresolvedMacrosFeatureOwnDefineIfndefBefore25() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2128: OTP 24 and older have no predefined FEATURE_ENABLED, so a use without an own -define is undefined
  public void testUnresolvedMacrosFeatureNoDefineBefore25() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2128: the bare-token use, FEATURE_AVAILABLE and any arity are undefined too; not in -define bodies or conditionals
  public void testUnresolvedMacrosFeatureNoDefineCasesBefore25() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2128: a use guarded by -ifdef of the name is not reported
  public void testUnresolvedMacrosFeatureNoDefineIfdefBefore25() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2128: with the macro layer off too, a feature macro without a -define is undefined, whatever its arity
  public void testUnresolvedMacrosFeatureNoDefineOffBefore25() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, getTestRootDisposable());
    enableUnresolvedMacroInspection();
    doTest();
  }

  // issue 2051: OTP 24 and older have no predefined FEATURE_ENABLED(F), so the own -define is still the target
  public void testFeatureMacroOneArgumentResolvesBefore25() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    ErlangFile file = (ErlangFile) myFixture.configureByText(
      "a.erl",
      "-module(a).\n" +
      "-export([f/0]).\n" +
      "-define(FEATURE_ENABLED(A, B), {A, B}).\n" +
      "f() -> ?FEATURE_ENABLED(maybe_expr).\n");
    ErlangMacros use = PsiTreeUtil.findChildOfType(file, ErlangMacros.class);
    assertNotNull(use);
    PsiReference ref = use.getReference();
    assertNotNull(ref);
    assertEquals(file.getMacroses().get(0), ref.resolve());
  }
}
