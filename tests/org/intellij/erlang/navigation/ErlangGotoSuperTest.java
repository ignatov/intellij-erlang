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

package org.intellij.erlang.navigation;

import com.intellij.codeInsight.CodeInsightActionHandler;
import com.intellij.lang.CodeInsightActions;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.projectRoots.ProjectJdkTable;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.roots.ProjectRootManager;
import com.intellij.psi.PsiElement;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.testFramework.fixtures.BasePlatformTestCase;
import org.intellij.erlang.ErlangLanguage;
import org.intellij.erlang.psi.ErlangCallbackSpec;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;

import java.util.List;

public class ErlangGotoSuperTest extends BasePlatformTestCase {
  @Override
  protected String getTestDataPath() {
    return "testData/navigation/goto_super/";
  }

  public void testSingleFunction() {
    doTest(1, getTestName(true) + ".erl", "test_behaviour.erl");
  }

  public void testNotSpecifiedBehavioursAreNotSuggested() {
    doTest(1, "singleFunction.erl", "test_behaviour.erl", "test_behaviour2.erl");
  }

  public void testTwoFunctions() {
    doTest(2, getTestName(true) + ".erl", "test_behaviour.erl", "test_behaviour2.erl");
  }

  public void testUnquotedMaybeCallback() {
    Sdk sdk = ErlangSdkType.createMockSdk("testData/mockSdk-R15B02/", new ErlangSdkRelease("24", "12.0"));
    Sdk prevSdk = ProjectRootManager.getInstance(getProject()).getProjectSdk();
    ApplicationManager.getApplication().runWriteAction(() -> {
      ProjectJdkTable.getInstance().addJdk(sdk, getTestRootDisposable());
      ProjectRootManager.getInstance(getProject()).setProjectSdk(sdk);
    });
    try {
      myFixture.addFileToProject("b_maybe.erl", "-module(b_maybe).\n-callback maybe() -> ok.\n");
      myFixture.configureByText("m_maybe.erl", "-module(m_maybe).\n-behaviour(b_maybe).\n-export([maybe/0]).\n<caret>maybe() -> ok.\n");
      PsiElement focusedElement = myFixture.getFile().findElementAt(myFixture.getEditor().getCaretModel().getOffset());
      ErlangFunction function = PsiTreeUtil.getParentOfType(focusedElement, ErlangFunction.class);
      assertNotNull(function);
      List<ErlangCallbackSpec> callbackSpecs = ErlangNavigationUtil.getCallbackSpecs(function);
      assertEquals(1, callbackSpecs.size());
      assertEquals("maybe", ErlangPsiImplUtil.getCallbackSpecName(callbackSpecs.get(0)));
    }
    finally {
      ApplicationManager.getApplication().runWriteAction(() -> ProjectRootManager.getInstance(getProject()).setProjectSdk(prevSdk));
    }
  }

  private void doTest(int expectedCallbacksCount, String... filesToLoad) {
    myFixture.configureByFiles(filesToLoad);

    CodeInsightActionHandler handler = CodeInsightActions.GOTO_SUPER.forLanguage(ErlangLanguage.INSTANCE);
    assertNotNull("GotoSuperHandler for Erlang was not found.", handler);

    PsiElement focusedElement = myFixture.getFile().findElementAt(myFixture.getEditor().getCaretModel().getOffset());
    ErlangFunction function = PsiTreeUtil.getParentOfType(focusedElement, ErlangFunction.class);

    assertNotNull("Invalid test data. A caret should be placed to function.", function);

    List<ErlangCallbackSpec> callbackSpecFuns = ErlangNavigationUtil.getCallbackSpecs(function);

    assertEquals("Unexpected callbacks count.", expectedCallbacksCount, callbackSpecFuns.size());

    for (ErlangCallbackSpec callbackSpecFun : callbackSpecFuns) {
      assertEquals("Unexpected function signature.",
        ErlangPsiImplUtil.createFunctionPresentation(function),
        ErlangPsiImplUtil.createFunctionPresentationFromCallbackSpec(callbackSpecFun));
    }
  }
}
