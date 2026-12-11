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
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiManager;
import com.intellij.psi.PsiReference;
import com.intellij.refactoring.BaseRefactoringProcessor;
import com.intellij.refactoring.rename.RenameProcessor;
import com.intellij.testFramework.HeavyPlatformTestCase;
import com.intellij.testFramework.PsiTestUtil;
import com.intellij.util.IncorrectOperationException;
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

  public void testRenameToExistingModuleIsReportedAsConflict() throws Exception {
    VirtualFile root = createSourceRoot();
    VirtualFile a = createFile(root, "a.erl", "-module(a).\n-export([f/0]).\nf() -> ok.\n");
    createFile(root, "b.erl", "-module(b).\n");
    try {
      new RenameProcessor(getProject(), moduleOf(a), "b", false, false).run();
      fail("the rename must be refused");
    }
    catch (BaseRefactoringProcessor.ConflictsInTestsException e) {
      assertTrue(e.getMessage(), e.getMessage().contains("b.erl already exists"));
    }
    assertEquals("a.erl", a.getName());
  }

  public void testRenameFromCallToExistingModuleKeepsCallers() throws Exception {
    VirtualFile root = createSourceRoot();
    VirtualFile a = createFile(root, "a.erl", "-module(a).\n-export([f/0]).\nf() -> ok.\n");
    createFile(root, "b.erl", "-module(b).\n");
    String callerText = "-module(c).\n-export([g/0]).\ng() -> a:f().\n";
    VirtualFile c = createFile(root, "c.erl", callerText);
    PsiFile cFile = PsiManager.getInstance(getProject()).findFile(c);
    assertNotNull(cFile);
    PsiReference reference = cFile.findReferenceAt(callerText.indexOf("a:f"));
    assertNotNull(reference);
    PsiElement target = reference.resolve();
    assertInstanceOf(target, ErlangModule.class);
    assertThrows(BaseRefactoringProcessor.ConflictsInTestsException.class,
                 () -> new RenameProcessor(getProject(), target, "b", false, false).run());
    PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
    assertEquals(callerText, cFile.getText());
    assertEquals("a.erl", a.getName());
  }

  public void testRenameToFreeNameRenamesFileModuleAndCallers() throws Exception {
    VirtualFile root = createSourceRoot();
    VirtualFile a = createFile(root, "a.erl", "-module(a).\n-export([f/0]).\nf() -> ok.\n");
    VirtualFile c = createFile(root, "c.erl", "-module(c).\n-export([g/0]).\ng() -> a:f().\n");
    new RenameProcessor(getProject(), moduleOf(a), "d", false, false).run();
    PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
    assertEquals("d.erl", a.getName());
    assertEquals("-module(d).\n-export([f/0]).\nf() -> ok.\n", PsiManager.getInstance(getProject()).findFile(a).getText());
    assertEquals("-module(c).\n-export([g/0]).\ng() -> d:f().\n", PsiManager.getInstance(getProject()).findFile(c).getText());
  }

  public void testRenameToNameOfFileInAnotherDirectory() throws Exception {
    VirtualFile root = createSourceRoot();
    VirtualFile src = createChildDirectory(root, "src");
    VirtualFile other = createChildDirectory(root, "other");
    VirtualFile a = createFile(src, "a.erl", "-module(a).\n-export([f/0]).\nf() -> ok.\n");
    createFile(other, "b.erl", "-module(b).\n");
    new RenameProcessor(getProject(), moduleOf(a), "b", false, false).run();
    PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
    assertEquals("b.erl", a.getName());
    assertEquals("-module(b).\n-export([f/0]).\nf() -> ok.\n", PsiManager.getInstance(getProject()).findFile(a).getText());
  }

  public void testSetNameToExistingFileFailsAndKeepsModule() throws Exception {
    VirtualFile root = createSourceRoot();
    VirtualFile a = createFile(root, "a.erl", "-module(a).\n-export([f/0]).\nf() -> ok.\n");
    createFile(root, "b.erl", "-module(b).\n");
    ErlangModule module = moduleOf(a);
    assertThrows(IncorrectOperationException.class,
                 () -> WriteCommandAction.runWriteCommandAction(getProject(), () -> { module.setName("b"); }));
    PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
    assertEquals("a.erl", a.getName());
    assertTrue(PsiManager.getInstance(getProject()).findFile(a).getText().startsWith("-module(a)."));
  }

  private VirtualFile createSourceRoot() {
    VirtualFile root = getTempDir().createVirtualDir();
    PsiTestUtil.addSourceRoot(getModule(), root);
    return root;
  }

  private static VirtualFile createFile(VirtualFile directory, String name, String text) {
    VirtualFile file = createChildData(directory, name);
    setFileText(file, text);
    return file;
  }

  private ErlangModule moduleOf(VirtualFile file) {
    ErlangFile erlangFile = (ErlangFile) PsiManager.getInstance(getProject()).findFile(file);
    assertNotNull(erlangFile);
    ErlangModule module = erlangFile.getModule();
    assertNotNull(module);
    return module;
  }
}
