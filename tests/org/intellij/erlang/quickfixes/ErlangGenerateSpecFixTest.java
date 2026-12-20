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

package org.intellij.erlang.quickfixes;

import com.intellij.codeInspection.InspectionManager;
import com.intellij.codeInspection.ProblemHighlightType;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.fileEditor.FileEditorManager;

public class ErlangGenerateSpecFixTest extends ErlangQuickFixTestBase {
  @Override
  protected String getTestDataPath() {
    return "testData/quickfixes/generate_spec/";
  }

  private void doGenerateSpecTest() { doTest(ErlangGenerateSpecFix.NAME); }

  public void testNoArgs()          { doGenerateSpecTest(); }
  public void testWithArgs()        { doGenerateSpecTest(); }
  public void testMultipleClauses() { doGenerateSpecTest(); }
  public void testMultipleClausesDifferentReturnTypes() { doGenerateSpecTest(); }
  public void testQuotedName()      { doGenerateSpecTest(); }
  public void testQuotedNameWithArgs() { doGenerateSpecTest(); }
  public void testMacroName()       { doGenerateSpecTest(); }
  public void testQuotedNameLikeMacroSpec() { doGenerateSpecTest(); }
  public void testProductWithUnknownOperand() { doGenerateSpecTest(); }
  public void testProductWithFloatOperand() { doGenerateSpecTest(); }
  public void testIntegerDivision() { doGenerateSpecTest(); }
  public void testReturnListThenString() { doGenerateSpecTest(); }
  public void testReturnStringThenList() { doGenerateSpecTest(); }
  public void testReturnIntegerThenFloat() { doGenerateSpecTest(); }
  public void testArgListThenString() { doGenerateSpecTest(); }
  public void testReturnIntegerFloatInteger() { doGenerateSpecTest(); }
  public void testReturnCallOfFunctionWithSpec() { doGenerateSpecTest(); }
  public void testCharPattern() { doGenerateSpecTest(); }
  public void testProductOfChars() { doGenerateSpecTest(); }
  public void testReturnCharThenInteger() { doGenerateSpecTest(); }
  public void testNegatedNumbers() { doGenerateSpecTest(); }
  public void testRecordArgument() { doGenerateSpecTest(); }
  public void testMacroRecordArgument() { doGenerateSpecTest(); }
  public void testMacroArgumentsInLaterClause() { doGenerateSpecTest(); }
  public void testMacroReturnValue() { doGenerateSpecTest(); }
  public void testMacroArgument() { doGenerateSpecTest(); }
  public void testModuleMacroReturnValue() { doGenerateSpecTest(); }
  public void testAtomMacroReturnValue() { doGenerateSpecTest(); }
  public void testConditionalAtomMacroReturnValue() { doGenerateSpecTest(); }
  public void testEmptyClauseBody() { doGenerateSpecTest(); }
  public void testClauseWithoutBody() { doGenerateSpecTest(); }
  public void testLiteralBoundArgument() { doGenerateSpecTest(); }
  public void testMaxExpressionBoundArguments() { doGenerateSpecTest(); }
  public void testLiteralBoundArgumentMultipleClauses() { doGenerateSpecTest(); }

  public void testNoActionIfSpecExists() { doNoActionIfSpecExistsTest(); }
  public void testNoActionIfSpecExistsMacroName() { doNoActionIfSpecExistsTest(); }
  public void testNoActionIfSpecExistsModuleMacroName() { doNoActionIfSpecExistsTest(); }

  private void doNoActionIfSpecExistsTest() {
    String testName = getTestName(true);
    myFixture.configureByFile(testName + ".erl");
    assertNoIntentionsAvailable(ErlangGenerateSpecFix.NAME,
                                "Generate spec fix should not be available if spec already exists.");
  }

  public void testFamilyName() {
    ErlangGenerateSpecFix fix = new ErlangGenerateSpecFix();
    assertEquals(ErlangGenerateSpecFix.NAME, fix.getFamilyName());
    assertEquals(ErlangGenerateSpecFix.NAME, fix.getName());
  }

  public void testApplyFixOnFunction() {
    myFixture.configureByFile(getTestName(true) + ".erl");
    applyFixAtCaret();
    myFixture.checkResultByFile(getTestName(true) + "-after.erl");
  }

  public void testApplyFixOutsideFunction() {
    myFixture.configureByFile(getTestName(true) + ".erl");
    String before = myFixture.getEditor().getDocument().getText();
    applyFixAtCaret();
    assertEquals(before, myFixture.getEditor().getDocument().getText());
  }

  public void testApplyFixWithoutEditor() {
    myFixture.configureByFile(getTestName(true) + ".erl");
    String before = myFixture.getEditor().getDocument().getText();
    FileEditorManager.getInstance(getProject()).closeFile(myFixture.getFile().getVirtualFile());
    assertNull(FileEditorManager.getInstance(getProject()).getSelectedTextEditor());
    applyFixAtCaret();
    assertEquals(before, myFixture.getEditor().getDocument().getText());
  }

  private void applyFixAtCaret() {
    var element = myFixture.getFile().findElementAt(myFixture.getCaretOffset());
    assertNotNull(element);
    var fix = new ErlangGenerateSpecFix();
    var descriptor = InspectionManager.getInstance(getProject())
      .createProblemDescriptor(element, fix.getName(), fix, ProblemHighlightType.GENERIC_ERROR_OR_WARNING, true);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> fix.applyFix(getProject(), descriptor));
  }
}
