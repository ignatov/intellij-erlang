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

package org.intellij.erlang.structureView;

import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.PlatformTestUtil;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import org.intellij.erlang.ErlangBreadcrumbsProvider;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

// before OTP 25 maybe is a plain atom, so the IDE shows and writes it without quotes
public class ErlangMaybeBeforeOtp25Test extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return new DefaultLightProjectDescriptor() {
      @Override
      public Sdk getSdk() {
        return ErlangSdkType.createMockSdk("testData/mockSdk-R15B02/", ErlangSdkRelease.V_R15B02);
      }
    };
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    setUpProjectSdk();
  }

  public void testToAtomName() {
    assertEquals("maybe", ErlangPsiImplUtil.toAtomName("maybe", getProject()));
    assertEquals("'div'", ErlangPsiImplUtil.toAtomName("div", getProject()));
  }

  public void testStructureViewAndBreadcrumbs() {
    ErlangFile file = (ErlangFile) myFixture.configureByText(ErlangFileType.MODULE, """
      -module(m).
      -export([maybe/1]).
      maybe(_) -> ok.
      """);
    ErlangFunction maybe = file.getFunction("maybe", 1);
    assertNotNull(maybe);
    assertEquals("maybe/1", new ErlangBreadcrumbsProvider().getElementInfo(maybe));
    myFixture.testStructureView(component -> {
      PlatformTestUtil.expandAll(component.getTree());
      PlatformTestUtil.assertTreeEqual(component.getTree(), """
        -aaa.erl
         maybe/1
        """);
    });
  }

  public void testRenameToMaybe() {
    myFixture.configureByText(ErlangFileType.MODULE, """
      -module(m).
      -export([foo/1]).
      f<caret>oo(_) -> ok.
      bar() -> foo(1).
      """);
    myFixture.renameElementAtCaret("maybe");
    myFixture.checkResult("""
      -module(m).
      -export([maybe/1]).
      maybe(_) -> ok.
      bar() -> maybe(1).
      """);
  }

  public void testCompletionInsertsPlainMaybe() {
    myFixture.configureByText(ErlangFileType.MODULE, """
      -module(m).
      -export([mayb<caret>]).
      maybe(_) -> ok.
      """);
    myFixture.completeBasic();
    myFixture.checkResult("""
      -module(m).
      -export([maybe/1<caret>]).
      maybe(_) -> ok.
      """);
  }
}
