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

import com.intellij.execution.process.ProcessOutput;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.editor.Document;
import com.intellij.openapi.fileEditor.FileDocumentManager;
import com.intellij.openapi.projectRoots.ProjectJdkTable;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.roots.ModuleRootModificationUtil;
import com.intellij.openapi.util.Ref;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiDocumentManager;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiManager;
import com.intellij.testFramework.HeavyPlatformTestCase;
import com.intellij.testFramework.InspectionsKt;
import com.intellij.testFramework.PsiTestUtil;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;

import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

public class ErlangDialyzerUnsavedDocumentTest extends HeavyPlatformTestCase {
  private static final String SAVED = "-module(a).\n-export([f/0]).\nf() -> 1 + a.\n";

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    Sdk sdk = ErlangSdkType.createMockSdk("testData/mockSdk-R15B02/", ErlangSdkRelease.V_R15B02);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> ProjectJdkTable.getInstance().addJdk(sdk, getTestRootDisposable()));
    ModuleRootModificationUtil.setModuleSdk(getModule(), sdk);
    InspectionsKt.enableInspectionTool(getProject(), new ErlangDialyzerInspection(), getTestRootDisposable());
  }

  public void testDialyzerSeesTheEditorText() throws Exception {
    VirtualFile root = getTempDir().createVirtualDir();
    PsiTestUtil.addContentRoot(getModule(), root);
    VirtualFile vFile = createChildData(root, "a.erl");
    setFileText(vFile, SAVED);

    Document document = FileDocumentManager.getInstance().getDocument(vFile);
    assertNotNull(document);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> document.insertString(SAVED.indexOf("f() ->"), "g() -> ok.\n"));
    PsiDocumentManager.getInstance(getProject()).commitDocument(document);
    assertTrue("the edit is not saved", FileDocumentManager.getInstance().isDocumentUnsaved(document));

    PsiFile file = PsiManager.getInstance(getProject()).findFile(vFile);
    assertNotNull(file);
    ErlangDialyzerExternalAnnotator annotator = new ErlangDialyzerExternalAnnotator();
    ErlangDialyzerExternalAnnotator.State state = annotator.collectInformation(file);
    assertNotNull(state);

    // stands in for the dialyzer process, which reads the module from the file system
    Ref<String> analyzed = Ref.create();
    annotator.doAnnotate(state, s -> {
      try {
        analyzed.set(Files.readString(Path.of(vFile.getPath()), StandardCharsets.UTF_8));
      }
      catch (IOException e) {
        throw new UncheckedIOException(e);
      }
      ProcessOutput output = new ProcessOutput();
      output.setExitCode(0);
      return output;
    });

    assertEquals("Dialyzer must analyze the text of the editor, not the last saved text", document.getText(), analyzed.get());
  }
}
