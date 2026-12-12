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

package org.intellij.erlang.resolve;

import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiReference;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import org.intellij.erlang.inspection.ErlangUnresolvedFunctionInspection;
import org.intellij.erlang.psi.ErlangFunctionCallExpression;
import org.intellij.erlang.psi.ErlangGlobalFunctionCallExpression;
import org.intellij.erlang.psi.ErlangModuleRef;
import org.intellij.erlang.psi.ErlangQAtom;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

public class ErlangModuleResolutionTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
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

  @Override
  protected String getTestDataPath() {
    return "testData/resolve/module/" + getTestName(true) + "/";
  }

  public void testKernelModulesAppearFirst() { doModuleRefTest("kernel-2.15.2/src/file.erl", "test.erl", "file.erl"); }
  public void testStdlibModulesAppearFirst() { doModuleRefTest("stdlib-1.18.2/src/io.erl", "test.erl", "io.erl"); }
  public void testUserModulesAppearFirst()   { doModuleRefTest("eunit.erl", "test.erl", "eunit.erl"); }
  // #1497: the function of a remote call goes to the copy of the module that its module name goes to
  public void testUserModuleFunctionsAppearFirst() {
    myFixture.configureByFiles("test.erl", "eunit.erl");
    assertEquals("/src/eunit.erl", resolvedPath(getElementAtCaret(ErlangFunctionCallExpression.class).getReference()));
    ErlangGlobalFunctionCallExpression call = getElementAtCaret(ErlangGlobalFunctionCallExpression.class);
    assertEquals("/src/eunit.erl", resolvedPath(call.getModuleRef().getReference()));
  }

  // #1688: the project copy that the module name goes to has no start/0, so the call must not resolve to the SDK copy
  public void testUserModuleLacksFunction() {
    myFixture.configureByFiles("test.erl", "eunit.erl");
    ErlangGlobalFunctionCallExpression call = getElementAtCaret(ErlangGlobalFunctionCallExpression.class);
    assertEquals("/src/eunit.erl", resolvedPath(call.getModuleRef().getReference()));
    PsiReference reference = getElementAtCaret(ErlangFunctionCallExpression.class).getReference();
    PsiElement target = reference != null ? reference.resolve() : null;
    assertNull("start/0 resolved to " + (target != null ? target.getContainingFile().getVirtualFile().getPath() : null), target);
  }

  public void testUserModuleLacksFunctionIsUnresolved() {
    myFixture.enableInspections(ErlangUnresolvedFunctionInspection.class);
    myFixture.addFileToProject("eunit.erl", "-module(eunit).\n-export([test/1]).\ntest(_) -> ok.\n");
    myFixture.configureByText("test.erl", """
      -module(test).
      -export([foo/0]).
      foo() -> eunit:test(x), eunit:<warning descr="Unresolved function start/0">start</warning>().
      """);
    myFixture.checkHighlighting();
  }

  public void testUserModuleFunctionFromInclude() {
    myFixture.addFileToProject("eunit_start.hrl", "start() -> ok.\n");
    myFixture.addFileToProject("eunit.erl", "-module(eunit).\n-export([start/0]).\n-include(\"eunit_start.hrl\").\n");
    myFixture.configureByText("test.erl", "-module(test).\nfoo() -> eunit:st<caret>art().\n");
    assertEquals("/src/eunit_start.hrl", resolvedPath(getElementAtCaret(ErlangFunctionCallExpression.class).getReference()));
  }

  // two project copies: when the copy the module name goes to lacks the function, a later project copy is tried
  public void testFunctionInLaterProjectCopy() {
    myFixture.addFileToProject("a/dup.erl", "-module(dup).\n-export([g/0]).\ng() -> ok.\n");
    myFixture.addFileToProject("bb/dup.erl", "-module(dup).\n-export([f/0]).\nf() -> ok.\n");
    myFixture.configureByText("caller.erl", "-module(caller).\nfoo() -> dup:f<caret>().\n");
    ErlangGlobalFunctionCallExpression call = getElementAtCaret(ErlangGlobalFunctionCallExpression.class);
    assertEquals("/src/a/dup.erl", resolvedPath(call.getModuleRef().getReference()));
    assertEquals("/src/bb/dup.erl", resolvedPath(getElementAtCaret(ErlangFunctionCallExpression.class).getReference()));
  }

  public void testModuleVariableInSpec() { doParameterTest("variableInArguments.erl", "variableInArguments.erl"); }
  public void testModuleTypeInSpec()     { doParameterTest("typeInArguments.erl", "typeInArguments.erl"); }


  private void doModuleRefTest(String expectedPath, String ... filePaths) {
    doTest(ErlangModuleRef.class, expectedPath, filePaths);
  }

  private void doParameterTest(String expectedPath, String ... filePaths) {
    doTest(ErlangQAtom.class, expectedPath, filePaths);
  }

  private void doTest(@NotNull Class<? extends PsiElement> clazz, String expectedPath, String... filePaths) {
    myFixture.configureByFiles(filePaths);
    String actualModulePath = resolvedPath(getElementAtCaret(clazz).getReference());
    assertTrue("Expected path: *" + expectedPath + ", Actual: " + actualModulePath,
               actualModulePath.endsWith(expectedPath));
  }

  @NotNull
  private static String resolvedPath(@Nullable PsiReference reference) {
    PsiElement module = reference != null ? reference.resolve() : null;
    PsiFile containingFile = module != null ? module.getContainingFile() : null;
    VirtualFile virtualFile = containingFile != null ? containingFile.getVirtualFile() : null;
    assertNotNull(virtualFile);
    return virtualFile.getPath();
  }
  //TODO add small IDE tests
  //TODO test source roots are preferred to plain directories
  //TODO test plain directories are preferred to hidden directories
}
