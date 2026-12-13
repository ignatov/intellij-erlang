/*
 * Copyright 2012-2015 Sergey Ignatov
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

package org.intellij.erlang.refactoring;

import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.application.WriteAction;
import com.intellij.openapi.vcs.readOnlyHandler.ReadonlyStatusHandlerImpl;
import com.intellij.openapi.vfs.ReadonlyStatusHandler;
import com.intellij.psi.PsiElement;
import com.intellij.refactoring.util.CommonRefactoringUtil;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.refactoring.introduce.ErlangExtractFunctionHandler;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.HashSet;
import java.util.Set;

public class ErlangExtractFunctionTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected String getTestDataPath() {
    return "testData/refactoring/extract_function";
  }

  public void testSimple() { doTest(); }
  public void testLeadingOperandsOfChain() { doTest(); }
  public void testLeadingOperandsOfLongerChain() { doTest(); }
  public void testLeadingOperandsOfChainAtCaret() { doTest(); }
  public void testAtom()   { doTest(); }
  public void testQuotedAtom() { doTest(); }
  public void testQuotedAtomNotAWord() { doTest(); }
  public void testUpperCaseQuotedAtom() { doTest(); }
  public void testModuleMacro() { doTest(); }
  public void testQuotedAtomWithAcronym() { doTest(); }
  public void testCaretInExpression() { doTest(); }
  public void testSelectionEndsWithSemicolon() { doTest(); }
  public void testSelectionEndsWithDot() { doTest(); }
  public void testVariableNotUsedAfterSelection() { doTest(); }
  public void testCaretInCaseClausePattern() { doTest(); }
  public void testSelectionInBodyOfGuardedClause() { doTest(); }
  public void testSelectionOfComprehensionFilter() { doTest(); }
  public void testProposedNameGetsSuffix() { doTest(); }
  public void testProposedNameSkipsTakenSuffix() { doTest(); }
  public void testProposedNameWithOtherArity() { doTest(); }
  public void testProposedNameIsNotImportedFunction() { doTest(); }

  public void testProposedNameIsNotAnExistingFunction() {
    myFixture.configureByFile(getTestName(true) + ".erl");
    invokeHandler();
    Set<String> seen = new HashSet<>();
    for (ErlangFunction function : ((ErlangFile) myFixture.getFile()).getFunctions()) {
      String nameAndArity = function.getName() + "/" + function.getArity();
      assertTrue("Function " + nameAndArity + " is defined twice:\n" + myFixture.getEditor().getDocument().getText(),
                 seen.add(nameAndArity));
    }
  }

  public void testCaretOutsideClauseBody()           { doTestCannotPerform(); }
  public void testSelectionOfTrailingWhitespace()    { doTestCannotPerform(); }
  public void testSelectionOfLeadingWhitespace()     { doTestCannotPerform(); }
  public void testSelectionInLeftPartOfAssignment()  { doTestCannotPerform(); }
  public void testSelectionStartsInsideExpression()  { doTestCannotPerform(); }
  public void testSelectionInFunctionClauseGuard()   { doTestCannotPerform(); }
  public void testSelectionInClauseHeadPattern()     { doTestCannotPerform(); }
  public void testSelectionOfGuardSequence()         { doTestCannotPerform(); }
  public void testSelectionInCaseClauseGuard()       { doTestCannotPerform(); }
  public void testSelectionInGeneratorPattern()      { doTestCannotPerform(); }

  public void testReadOnlyFile() throws Exception {
    myFixture.configureByText("readOnly.erl", "foo() ->\n    <selection>ok</selection>,\n    not.\n");
    String before = myFixture.getEditor().getDocument().getText();
    ReadonlyStatusHandlerImpl handler = (ReadonlyStatusHandlerImpl) ReadonlyStatusHandler.getInstance(getProject());
    WriteAction.runAndWait(() -> myFixture.getFile().getVirtualFile().setWritable(false));
    handler.setClearReadOnlyInTests(false);
    try {
      invokeHandler();
    }
    finally {
      handler.setClearReadOnlyInTests(false);
      WriteAction.runAndWait(() -> myFixture.getFile().getVirtualFile().setWritable(true));
    }
    assertEquals(before, myFixture.getEditor().getDocument().getText());
    assertEquals("ok", myFixture.getEditor().getSelectionModel().getSelectedText());
  }

  public void testInvokeWithElementsDoesNothing() {
    myFixture.configureByText("elements.erl", "foo() ->\n    ok.\n");
    String before = myFixture.getEditor().getDocument().getText();
    PsiElement[] elements = {myFixture.getFile().getFirstChild()};
    new ErlangExtractFunctionHandler().invoke(myFixture.getProject(), elements, null);
    assertEquals(before, myFixture.getEditor().getDocument().getText());
  }

  private void doTestCannotPerform() {
    myFixture.configureByFile(getTestName(true) + ".erl");
    String before = myFixture.getEditor().getDocument().getText();
    try {
      invokeHandler();
      fail("The refactoring must be refused");
    }
    catch (CommonRefactoringUtil.RefactoringErrorHintException e) {
      assertEquals("Cannot perform refactoring", e.getMessage());
    }
    assertEquals(before, myFixture.getEditor().getDocument().getText());
  }

  private void invokeHandler() {
    ApplicationManager.getApplication().runWriteAction(() -> new ErlangExtractFunctionHandler().invoke(myFixture.getProject(), myFixture.getEditor(), myFixture.getFile(), null));
  }

  private void doTest() {
    myFixture.configureByFile(getTestName(true) + ".erl");
    ApplicationManager.getApplication().runWriteAction(() -> new ErlangExtractFunctionHandler().invoke(myFixture.getProject(), myFixture.getEditor(), myFixture.getFile(), null));
    myFixture.checkResultByFile(getTestName(true) + "-after.erl");
  }
}
