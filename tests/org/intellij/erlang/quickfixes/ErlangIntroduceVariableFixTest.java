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

package org.intellij.erlang.quickfixes;

import com.intellij.openapi.application.WriteAction;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.roots.ProjectRootManager;
import org.intellij.erlang.inspection.ErlangUnboundVariableInspection;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;

public class ErlangIntroduceVariableFixTest extends ErlangQuickFixTestBase {
  @Override
  protected void setUp() throws Exception {
    super.setUp();
    //noinspection unchecked
    myFixture.enableInspections(ErlangUnboundVariableInspection.class);
  }

  @Override
  protected String getTestDataPath() {
    return "testData/quickfixes/introduce_variable/";
  }

  public void testSimple() { doTest("Introduce variable"); }

  public void testNotAvailableInFunctionHeadMapKey() {
    myFixture.configureByText("a.erl", "-module(a).\nf(#{K<caret> := V}) -> V.\n");
    assertEmpty(myFixture.filterAvailableIntentions("Introduce variable"));
  }

  public void testAvailableInGeneratorMapKey() {
    myFixture.configureByText("a.erl", "-module(a).\nf(L) -> [V || #{K<caret> := V} <- L].\n");
    assertNotEmpty(myFixture.filterAvailableIntentions("Introduce variable"));
  }

  public void testNotAvailableForUnsafeMaybeVariable() { // issue 2379
    ProjectRootManager rootManager = ProjectRootManager.getInstance(getProject());
    Sdk prevSdk = rootManager.getProjectSdk();
    Sdk sdk25 = ErlangSdkType.createMockSdk("testData/mockSdk-R25/", ErlangSdkRelease.V_25_0);
    WriteAction.run(() -> rootManager.setProjectSdk(sdk25));
    try {
      myFixture.configureByText("a.erl", "-module(a).\nf(A) -> maybe X ?= A, X else {error, Y} -> {<caret>X, Y} end.\n");
      assertEmpty(myFixture.filterAvailableIntentions("Introduce variable"));

      myFixture.configureByText("b.erl", "-module(b).\nf(A) -> maybe X ?= A, X else {error, Y} -> {<caret>Z, Y} end.\n");
      assertNotEmpty(myFixture.filterAvailableIntentions("Introduce variable"));
    }
    finally {
      WriteAction.run(() -> rootManager.setProjectSdk(prevSdk));
    }
  }
}
