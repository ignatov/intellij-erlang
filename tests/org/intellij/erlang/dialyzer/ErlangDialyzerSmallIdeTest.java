/*
 * Copyright 2012-2026 Sergey Ignatov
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

package org.intellij.erlang.dialyzer;

import com.intellij.psi.PsiFile;
import org.intellij.erlang.sdk.ErlangSdkForSmallIdes;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

public class ErlangDialyzerSmallIdeTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final String SDK_HOME = "testData/mockSdk-R15B02/";

  public ErlangDialyzerSmallIdeTest() {
    super(true);
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    // we create an sdk here so that we have sdk version cached
    ErlangSdkType.createMockSdk(SDK_HOME, ErlangSdkRelease.V_R15B02);
    ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), SDK_HOME);
    myFixture.enableInspections(ErlangDialyzerInspection.class);
  }

  @Override
  protected void tearDown() throws Exception {
    try {
      ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), "");
    }
    finally {
      super.tearDown();
    }
  }

  // the module has no SDK outside IntelliJ IDEA; the Erlang SDK path of Erlang External Tools must start Dialyzer
  public void testSdkPathOfExternalToolsIsUsed() {
    assertNotNull(ErlangSdkType.getSdkPath(getProject()));
    PsiFile file = myFixture.configureByText("foo.erl", "-module(foo).\n-export([f/0]).\n-spec f() -> atom().\nf() -> 1.\n");
    assertNotNull("Dialyzer is not started with the Erlang SDK of Erlang External Tools",
                  new ErlangDialyzerExternalAnnotator().collectInformation(file));
  }
}
