/*
 * Copyright 2012-2014 Sergey Ignatov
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

package org.intellij.erlang.info;

import com.intellij.lang.parameterInfo.CreateParameterInfoContext;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.application.ReadAction;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import org.intellij.erlang.ErlangParameterInfoHandler;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.Arrays;
import java.util.concurrent.TimeUnit;

public class Erlang27ParameterInfoHandlerTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return new DefaultLightProjectDescriptor() {
      @Override
      public Sdk getSdk() {
        return ErlangSdkType.createMockSdk("testData/mockSdk-R27/", ErlangSdkRelease.V_27_0);
      }
    };
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    setUpProjectSdk();
  }

  // erlc 27: "function hash/2 undefined"; erlang:hash/2 was removed in OTP 20 and is no longer a BIF
  public void testRemovedBifHasNoParameterInfo() throws Exception {
    myFixture.configureByText("a.erl", "bar() -> hash(<caret>).");
    ErlangParameterInfoHandler handler = new ErlangParameterInfoHandler();
    CreateParameterInfoContext context =
      new ErlangParameterInfoHandlerTest.MockCreateParameterInfoContext(myFixture.getEditor(), myFixture.getFile());
    ApplicationManager.getApplication()
      .executeOnPooledThread(() -> ReadAction.compute(() -> handler.findElementForParameterInfo(context)))
      .get(1, TimeUnit.MINUTES);
    Object[] items = context.getItemsToShow();
    assertTrue(Arrays.toString(items), items == null || items.length == 0);
  }
}
