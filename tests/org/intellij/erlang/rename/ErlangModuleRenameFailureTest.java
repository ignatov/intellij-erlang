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

package org.intellij.erlang.rename;

import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.projectRoots.ProjectJdkTable;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.roots.ModuleRootModificationUtil;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiDocumentManager;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiManager;
import com.intellij.refactoring.rename.RenameProcessor;
import com.intellij.testFramework.HeavyPlatformTestCase;
import com.intellij.testFramework.PsiTestUtil;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangModule;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;

// the files are on the local file system, which refuses to rename a file to the name of an existing one
public class ErlangModuleRenameFailureTest extends HeavyPlatformTestCase {
  @Override
  protected void setUp() throws Exception {
    super.setUp();
    Sdk sdk = ErlangSdkType.createMockSdk("testData/mockSdk-R15B02/", ErlangSdkRelease.V_R15B02);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> ProjectJdkTable.getInstance().addJdk(sdk, getTestRootDisposable()));
    ModuleRootModificationUtil.setModuleSdk(getModule(), sdk);
  }

  // issue 2032
  public void testRenameToExistingModuleKeepsCallers() throws Exception {
    VirtualFile root = getTempDir().createVirtualDir();
    PsiTestUtil.addSourceRoot(getModule(), root);
    VirtualFile a = createChildData(root, "a.erl");
    setFileText(a, "-module(a).\n-export([f/0]).\nf() -> ok.\n");
    setFileText(createChildData(root, "b.erl"), "-module(b).\n");
    VirtualFile c = createChildData(root, "c.erl");
    setFileText(c, "-module(c).\n-export([g/0]).\ng() -> a:f().\n");

    PsiManager psiManager = PsiManager.getInstance(getProject());
    ErlangFile aFile = (ErlangFile) psiManager.findFile(a);
    assertNotNull(aFile);
    ErlangModule module = aFile.getModule();
    assertNotNull(module);

    try {
      new RenameProcessor(getProject(), module, "b", false, false).run();
    }
    catch (RuntimeException ignored) {
      // refusing the rename is a correct outcome
    }
    PsiDocumentManager.getInstance(getProject()).commitAllDocuments();

    PsiFile cFile = psiManager.findFile(c);
    assertNotNull(cFile);
    String callerText = cFile.getText();
    String moduleText = aFile.getText();
    String fileName = a.getName();
    assertEquals("the rename must be refused or done completely, not only in the callers: "
                 + "the module file is " + fileName + " with <" + moduleText + ">",
                 "-module(c).\n-export([g/0]).\ng() -> a:f().\n", callerText);
  }
}
