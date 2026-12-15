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

package org.intellij.erlang.documentation;

import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiReference;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.impl.ErlangMacroResolve;
import org.intellij.erlang.sdk.ErlangSdkForSmallIdes;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;

import java.util.List;

public class ErlangSmallIdeDocumentationProviderTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final String SDK_HOME = "testData/mockSdk-R15B02/";

  public ErlangSmallIdeDocumentationProviderTest() {
    super(true);
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    // we create an sdk here so that we have sdk version cached
    ErlangSdkType.createMockSdk(SDK_HOME, ErlangSdkRelease.V_R15B02);
    ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), SDK_HOME);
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

  // #2107: outside IntelliJ IDEA the Erlang SDK is the path of Erlang External Tools, never a project SDK
  public void testSdkFunctionHasExternalDoc() {
    myFixture.configureByText("test.erl", """
      -module(test).
      test() ->
          lists:for<caret>each(foo, bar).
      """);
    PsiReference reference = myFixture.getFile().findReferenceAt(myFixture.getEditor().getCaretModel().getOffset());
    PsiElement element = ErlangMacroResolve.firstTarget(reference);
    assertInstanceOf(element, ErlangFunction.class);
    assertEquals("lists.erl", element.getContainingFile().getName());
    ErlangDocumentationProvider provider = new ErlangDocumentationProvider();
    assertTrue("an OTP function must have the OTP documentation with the Erlang SDK of Erlang External Tools",
               provider.hasDocumentationFor(element, null));
    assertEquals(List.of("https://www.erlang.org/doc/apps/stdlib/lists.html#foreach/2"), provider.getUrlFor(element, null));
  }

  // #2107: the popup shows this local documentation when the OTP page cannot be fetched
  public void testGenerateDocSdkFunctionFromSource() {
    myFixture.configureByText("test.erl", """
      -module(test).
      test() ->
          lists:for<caret>each(foo, bar).
      """);
    PsiElement element = ErlangMacroResolve.firstTarget(
      myFixture.getFile().findReferenceAt(myFixture.getEditor().getCaretModel().getOffset()));
    assertInstanceOf(element, ErlangFunction.class);
    ErlangDocumentationProvider provider = new ErlangDocumentationProvider();
    assertTrue(provider.hasDocumentationFor(element, null));
    String doc = provider.generateDoc(element, null);
    assertNotNull(doc);
    assertTrue(doc, doc.startsWith("<pre><b>Specification:</b><br/> foreach(Fun, List) -&gt; ok when"));
  }

  public void testSdkModuleHasExternalDoc() {
    doTestGetUrls("https://www.erlang.org/doc/apps/stdlib/lists.html", """
      -module(test).
      test() ->
          lis<caret>ts:foreach(foo, bar).
      """);
  }

  public void testSdkTypeHasExternalDoc() {
    doTestGetUrls("https://www.erlang.org/doc/apps/kernel/file.html#t:file_info/0", """
      -module(test).
      -spec test(file:fil<caret>e_info()) -> ok.
      test(_FileInfo) -> ok.
      """);
  }

  public void testProjectFunctionHasNoExternalDoc() {
    myFixture.configureByText("test.erl", """
      -module(test).
      test() ->
          fo<caret>o().
      foo() -> ok.
      """);
    PsiElement element = ErlangMacroResolve.firstTarget(
      myFixture.getFile().findReferenceAt(myFixture.getEditor().getCaretModel().getOffset()));
    assertInstanceOf(element, ErlangFunction.class);
    ErlangDocumentationProvider provider = new ErlangDocumentationProvider();
    assertFalse(provider.hasDocumentationFor(element, null));
    assertNull(provider.getUrlFor(element, null));
  }

  private void doTestGetUrls(@NotNull String expected, @NotNull String text) {
    myFixture.configureByText("test.erl", text);
    PsiElement element = ErlangMacroResolve.firstTarget(
      myFixture.getFile().findReferenceAt(myFixture.getEditor().getCaretModel().getOffset()));
    assertNotNull(element);
    assertEquals(List.of(expected), new ErlangDocumentationProvider().getUrlFor(element, null));
  }
}
