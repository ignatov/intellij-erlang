package org.intellij.erlang.findUsages;

import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.psi.PsiErrorElement;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

// issue 2186: before OTP 25 maybe is an atom, so a function named maybe has usages like any other
public class ErlangFindUsagesBeforeOtp25Test extends ErlangLightPlatformCodeInsightFixtureTestCase {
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
  protected void setUp() throws Exception {
    super.setUp();
    setUpProjectSdk();
  }

  @Override
  protected String getTestDataPath() {
    return "testData/find-usages/";
  }

  public void testFunctionNamedMaybe()   { doTest(); }
  public void testFunctionNamedPerhaps() { doTest(); }

  private void doTest() {
    myFixture.configureByFile(getTestName(true) + ".erl");
    assertFalse(ErlangSdkType.getRelease(getProject()).erlangFeatureMaybe());
    assertNull(PsiTreeUtil.findChildOfType(myFixture.getFile(), PsiErrorElement.class));
    assertEquals(1, myFixture.findUsages(myFixture.getElementAtCaret()).size());
  }
}
