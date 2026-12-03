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

package org.intellij.erlang.stubs;

import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.editor.Document;
import com.intellij.openapi.fileEditor.FileDocumentManager;
import com.intellij.psi.PsiDocumentManager;
import com.intellij.psi.impl.DebugUtil;
import com.intellij.psi.impl.source.PsiFileImpl;
import com.intellij.psi.stubs.SerializationManagerEx;
import com.intellij.psi.stubs.Stub;
import com.intellij.psi.stubs.StubElement;
import com.intellij.util.ref.GCUtil;
import org.intellij.erlang.macrolayer.ErlangMacroLayer;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.util.List;

/**
 * #1927: ErlangFunctionStubElementType.deserialize threw EOFException at its last readBoolean (continuesASplitForm)
 * while the tree of a file was bound to its stub. The stub of every function, the last stub of a file included, must
 * read back what it wrote, and the tree must load over a stub that came from the index.
 */
public class ErlangFunctionStubSerializationTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected String getTestDataPath() {
    return "testData/stubs/";
  }

  public void testFunctionStubsRoundTrip() throws Exception {
    doTestRoundTrip(getTestName(false) + ".erl");
  }

  public void testSplitFormFunctionStubsRoundTrip() throws Exception {
    doTestRoundTrip(getTestName(false) + ".erl");
  }

  public void testTreeLoadsOverIndexStub() {
    doTestTreeLoadsOverIndexStub("FunctionStubsRoundTrip.erl");
    doTestTreeLoadsOverIndexStub("SplitFormFunctionStubsRoundTrip.erl");
  }

  // The highlighting of an edited file binds the tree to the stub that the index built from the unsaved document.
  public void testTreeLoadsOverStubOfUnsavedDocument() {
    PsiFileImpl file = (PsiFileImpl) getPsiManager().findFile(myFixture.copyFileToProject("SplitFormFunctionStubsRoundTrip.erl", "u.erl"));
    assertNotNull(file);
    Document document = FileDocumentManager.getInstance().getDocument(file.getVirtualFile());
    assertNotNull(document);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      document.insertString(document.getTextLength(), "\nlast() -> setup?PAR, hello().\n");
      PsiDocumentManager.getInstance(getProject()).commitDocument(document);
    });
    GCUtil.tryGcSoftlyReachableObjects();
    assertFalse(file.isContentsLoaded());
    List<ErlangFunction> fromStub = ((ErlangFile) file).getFunctions();
    assertNotNull(file.getNode());
    assertEquals(fromStub, ((ErlangFile) file).getFunctions());
  }

  private void doTestRoundTrip(String fileName) throws Exception {
    PsiFileImpl file = (PsiFileImpl) myFixture.configureByFile(fileName);
    StubElement<?> root = file.calcStubTree().getRoot();
    ByteArrayOutputStream out = new ByteArrayOutputStream();
    SerializationManagerEx.getInstanceEx().serialize(root, out);
    Stub read = SerializationManagerEx.getInstanceEx().deserialize(new ByteArrayInputStream(out.toByteArray()));
    assertEquals(DebugUtil.stubTreeToString(root), DebugUtil.stubTreeToString(read));

    List<ErlangFunction> fromTree = ((ErlangFile) file).getFunctions();
    int i = 0;
    for (Stub stub : read.getChildrenStubs()) {
      if (!(stub instanceof ErlangFunctionStub function)) continue;
      ErlangFunction psi = fromTree.get(i++);
      assertEquals(psi.getName(), function.getName());
      assertEquals(psi.getArity(), function.getArity());
      assertEquals(psi.isExported(), function.isExported());
      assertEquals(ErlangMacroLayer.continuesASplitForm(psi), function.continuesASplitForm());
    }
    assertEquals(fromTree.size(), i);
  }

  private void doTestTreeLoadsOverIndexStub(String fileName) {
    PsiFileImpl file = (PsiFileImpl) getPsiManager().findFile(myFixture.copyFileToProject(fileName, "idx_" + fileName));
    assertNotNull(file);
    assertNotNull(file.getStub());
    assertFalse(file.isContentsLoaded());
    List<ErlangFunction> fromStub = ((ErlangFile) file).getFunctions();
    assertFalse(fromStub.isEmpty());
    assertNotNull(file.getNode());
    assertTrue(file.isContentsLoaded());
    assertEquals(fromStub, ((ErlangFile) file).getFunctions());
  }
}
