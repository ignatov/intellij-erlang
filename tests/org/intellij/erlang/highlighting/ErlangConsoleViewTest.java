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

package org.intellij.erlang.highlighting;

import com.intellij.codeInsight.daemon.DaemonAnalyzerTestCase;
import com.intellij.execution.process.ProcessHandler;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.editor.Document;
import com.intellij.openapi.util.Disposer;
import com.intellij.pom.Navigatable;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.psi.PsiDocumentManager;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiReference;
import com.intellij.psi.impl.DebugUtil;
import com.intellij.psi.text.BlockSupport;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.refactoring.rename.RenameProcessor;
import org.intellij.erlang.console.ErlangConsoleView;
import org.intellij.erlang.inspection.ErlangUnboundVariableInspection;
import org.intellij.erlang.psi.ErlangParenthesizedExpression;
import org.intellij.erlang.psi.ErlangQVar;
import org.intellij.erlang.psi.impl.ErlangElementFactory;
import org.intellij.erlang.psi.impl.ErlangVarProcessor;

import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.OutputStream;
import java.util.HashMap;
import java.util.Map;

public class ErlangConsoleViewTest extends DaemonAnalyzerTestCase {
  private ErlangConsoleView myView;

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    myView = new ErlangConsoleView(getProject());
    System.setProperty("SHOULD_PERFORM_ACCESS_CHECK", "false");
  }

  public void testConsoleResolve() throws Exception {
    PsiFile file = myView.getFile();

    PsiDocumentManager instance = PsiDocumentManager.getInstance(getProject());
    final Document document = instance.getDocument(file);
    assert document != null;
    ApplicationManager.getApplication().runWriteAction(() -> WriteCommandAction.runWriteCommandAction(getProject(), () -> document.insertString(0, "C = A + B + <error>D</error>.")));
    instance.commitDocument(document);
    HashMap<String, ErlangQVar> map = new HashMap<>();
    map.put("A", (ErlangQVar) ErlangElementFactory.createQVarFromText(getProject(), "A"));
    map.put("B", (ErlangQVar) ErlangElementFactory.createQVarFromText(getProject(), "B"));
    file.putUserData(ErlangVarProcessor.ERLANG_VARIABLE_CONTEXT, map);
    myFile = file;
    myEditor = createEditor(file.getVirtualFile());
    assert myEditor != null;
    enableInspectionTool(new ErlangUnboundVariableInspection());
    doDoTest(true, false);
    String testName = getTestName(false);
    assertEquals(FileUtil.loadFile(new File(getTestDataPath() + testName + ".txt"), true), DebugUtil.psiToString(file, false));
  }

  public void testSentForgetClearsVariables() {
    ByteArrayOutputStream processInput = new ByteArrayOutputStream();
    attachToFakeProcess(processInput);

    myView.append("X = 42.");
    myView.execute();
    Map<String, ErlangQVar> context = myView.getFile().getOriginalFile().getUserData(ErlangVarProcessor.ERLANG_VARIABLE_CONTEXT);
    assertNotNull(context);
    assertTrue("variables bound by the sent text: " + context.keySet(), context.containsKey("X"));

    myView.append("f().");
    myView.execute();

    assertEquals("X = 42.\nf().\n", processInput.toString());
    assertTrue("variables left after f(): " + context.keySet(), context.isEmpty());
  }

  public void testSentSelectionBindsVariables() {
    ByteArrayOutputStream processInput = new ByteArrayOutputStream();
    attachToFakeProcess(processInput);

    myView.append("X = 42.");
    myView.execute();

    assertEquals("X = 42.\n", processInput.toString());
    Map<String, ErlangQVar> context = myView.getFile().getOriginalFile().getUserData(ErlangVarProcessor.ERLANG_VARIABLE_CONTEXT);
    assertNotNull(context);
    assertTrue("variables bound by the sent text: " + context.keySet(), context.containsKey("X"));
  }

  public void testSentVariableResolvesInLaterInput() {
    attachToFakeProcess(new ByteArrayOutputStream());

    myView.append("X = 42.");
    myView.execute();
    myView.append("X + 1.");
    PsiFile file = myView.getFile();
    Document document = myView.getConsoleEditor().getDocument();
    PsiDocumentManager.getInstance(getProject()).commitDocument(document);

    PsiElement x = file.findElementAt(0);
    ErlangQVar var = PsiTreeUtil.getParentOfType(x, ErlangQVar.class);
    assertNotNull(var);
    PsiReference reference = var.getReference();
    assertNotNull(reference);
    PsiElement resolved = reference.resolve();
    assertNotNull(resolved);
    assertTrue(resolved.isValid());
  }

  public void testSentVariableDeclarationOpensNoFile() {
    attachToFakeProcess(new ByteArrayOutputStream());

    myView.append("X = 42.");
    myView.execute();
    myView.append("X + X.");
    PsiFile file = myView.getFile();
    Document document = myView.getConsoleEditor().getDocument();
    PsiDocumentManager.getInstance(getProject()).commitDocument(document);

    ErlangQVar var = PsiTreeUtil.getParentOfType(file.findElementAt(0), ErlangQVar.class);
    assertNotNull(var);
    PsiReference reference = var.getReference();
    assertNotNull(reference);
    PsiElement resolved = reference.resolve();
    assertNotNull(resolved);
    assertFalse("the declaration is in " + resolved.getContainingFile().getVirtualFile(), resolved.isPhysical());
    assertFalse(((Navigatable) resolved).canNavigate());
  }

  public void testRenameInInputKeepsSentVariable() {
    attachToFakeProcess(new ByteArrayOutputStream());

    myView.append("X = 42.");
    myView.execute();
    myView.append("X + X.");
    PsiFile file = myView.getFile();
    Document document = myView.getConsoleEditor().getDocument();
    PsiDocumentManager.getInstance(getProject()).commitDocument(document);

    ErlangQVar var = PsiTreeUtil.getParentOfType(file.findElementAt(0), ErlangQVar.class);
    assertNotNull(var);
    PsiReference reference = var.getReference();
    assertNotNull(reference);
    PsiElement resolved = reference.resolve();
    assertNotNull(resolved);
    new RenameProcessor(getProject(), resolved, "Y", false, false).run();

    Map<String, ErlangQVar> context = file.getOriginalFile().getUserData(ErlangVarProcessor.ERLANG_VARIABLE_CONTEXT);
    assertNotNull(context);
    ErlangQVar remembered = context.get("X");
    assertNotNull(remembered);
    assertTrue(remembered.isValid());
    assertEquals("X", remembered.getText());
  }

  public void testCopyOfDeeplyNestedExpressionKeepsConsoleGrammar() {
    myView.append("(".repeat(3000) + "1" + ")".repeat(3000) + ".");
    PsiFile file = myView.getFile();
    PsiDocumentManager.getInstance(getProject()).commitDocument(myView.getConsoleEditor().getDocument());
    assertInstanceOf(file.getFirstChild(), ErlangParenthesizedExpression.class);
    assertTrue(BlockSupport.isTooDeep(file));

    PsiFile copy = (PsiFile) file.copy();

    assertEquals(file.getText(), copy.getText());
    assertInstanceOf(copy.getFirstChild(), ErlangParenthesizedExpression.class);
    assertEquals(elementTypes(file), elementTypes(copy));
  }

  private static String elementTypes(PsiFile file) {
    StringBuilder result = new StringBuilder();
    for (PsiElement child = file.getFirstChild(); child != null; child = child.getNextSibling()) {
      result.append(child.getNode().getElementType()).append('\n');
    }
    return result.toString();
  }

  private void attachToFakeProcess(ByteArrayOutputStream processInput) {
    myView.attachToProcess(new ProcessHandler() {
      @Override
      protected void destroyProcessImpl() {
        notifyProcessTerminated(0);
      }

      @Override
      protected void detachProcessImpl() {
        notifyProcessDetached();
      }

      @Override
      public boolean detachIsDefault() {
        return false;
      }

      @Override
      public OutputStream getProcessInput() {
        return processInput;
      }
    });
  }

  @Override
  protected String getTestDataPath() {
    return "testData/console/";
  }

  @Override
  public void tearDown() throws Exception {
    Disposer.dispose(myView);
    super.tearDown();
  }
}
