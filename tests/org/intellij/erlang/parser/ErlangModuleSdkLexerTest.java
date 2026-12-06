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

package org.intellij.erlang.parser;

import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.psi.PsiErrorElement;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.Collection;
import java.util.List;

// issue 2038: the release that decides whether maybe is a keyword is the one of the file's module SDK
public class ErlangModuleSdkLexerTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return new DefaultLightProjectDescriptor() {
      @Override
      public Sdk getSdk() {
        return ErlangSdkType.createMockSdk("testData/mockSdk-R18/", ErlangSdkRelease.V_18_0);
      }
    };
  }

  @Override
  protected String getTestDataPath() {
    return "testData/parser/moduleSdk/";
  }

  // control: the same file and SDK, with OTP 18 also set as the project SDK
  public void testMaybeIsAnAtomWithAnOldProjectSdk() {
    setUpProjectSdk();
    myFixture.configureByFile("maybeIsAnAtomWithAnOldModuleSdk.erl");
    assertEmpty(errors());
  }

  // no setUpProjectSdk(): OTP 18 is the module SDK only, the project SDK is unset
  public void testMaybeIsAnAtomWithAnOldModuleSdk() {
    myFixture.configureByFile(getTestName(true) + ".erl");
    assertNull(ErlangSdkType.getProjectSdkRelease(getProject()));
    ErlangSdkRelease fileRelease = ErlangSdkType.getRelease(myFixture.getFile());
    assertNotNull(fileRelease);
    assertEquals("18", fileRelease.getOtpRelease());
    assertFalse(fileRelease.erlangFeatureMaybe());
    assertEmpty(errors());
  }

  private List<String> errors() {
    Collection<PsiErrorElement> errors = PsiTreeUtil.findChildrenOfType(myFixture.getFile(), PsiErrorElement.class);
    return errors.stream().map(e -> e.getTextOffset() + ": " + e.getErrorDescription()).toList();
  }
}
