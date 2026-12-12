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

package org.intellij.erlang.refactoring;

import com.intellij.psi.PsiElement;
import com.intellij.refactoring.util.CommonRefactoringUtil;
import com.intellij.testFramework.fixtures.LightJavaCodeInsightFixtureTestCase;
import org.intellij.erlang.psi.ErlangQVar;

public class ErlangInlineVariableTest extends LightJavaCodeInsightFixtureTestCase {
  public void testSimple()                             { doTest(); }
  public void testFunExpression()                      { doTest(); }
  public void testLowPrecedence()                      { doTest(); }
  public void testSamePrecedenceRightOperand()         { doTest(); }
  public void testSamePrecedenceLeftOperand()          { doTest(); }
  public void testSamePrecedenceDiv()                  { doTest(); }
  public void testParenthesizedValue()                 { doTest(); }
  public void testListOpLeftOperand()                  { doTest(); }
  public void testListOpRightOperand()                 { doTest(); }
  public void testComparison()                         { doTest(); }
  public void testPrefix()                             { doTest(); }
  public void testCaseExpression()                     { doTest(); }
  public void testNestedCaseFormatting()               { doTest(); }
  public void testFunExpressionInline1()               { doTest(); }
  public void testFunExpressionInline2()               { doTest(); }
  public void testFunctionCallSubstitution()           { doTest(); }
  public void testFunctionCallSubstitutionWithArity1() { doTest(); }
  public void testFunctionCallSubstitutionWithArity2() { doTest(); }
  public void testFunctionCallSubstitutionRecordField() { doTest(); }
  public void testFunctionCallSubstitutionParenthesizedRecordField() { doTest(); }
  public void testFunctionCallSubstitutionCallResult() { doTest(); }
  public void testFunctionCallSubstitutionVariable() { doTest(); }
  public void testFunctionCallSubstitutionAtom() { doTest(); }
  public void testFunctionCallSubstitutionRemoteModule() { doTest(); }
  public void testOperatorValueInContainers()          { doTest(); }
  public void testOperatorValueInListTailAndComprehension() { doTest(); }
  public void testOperatorValueInParentheses()         { doTest(); }
  public void testOperatorValueAsRecordQualifier()     { doTest(); }
  public void testCallValueInBinaryComprehension()     { doTest(); }
  public void testChainedMatch()                       { doTest(); }
  public void testCallArgument()                       { doTest(); }
  public void testClauseHead()                         { doTestRefused(); }
  public void testMatchInPattern()                     { doTestRefused(); }
  public void testMacroBody()                          { doTest(); }
  public void testBinarySegmentValue()                 { doTest(); }
  public void testBinarySegmentSize()                  { doTest(); }
  public void testBinarySegmentCall()                  { doTest(); }
  public void testBinarySegmentPrefix()                { doTest(); }
  public void testBinarySegmentVariable()              { doTest(); }
  public void testBinarySegmentList()                  { doTest(); }
  public void testBinaryComprehensionTemplate()        { doTest(); }

  @Override
  protected String getTestDataPath() {
    return "testData/inline/";
  }

  private void doTest() {
    String testName = getTestName(true);
    myFixture.configureByFile(testName + ".erl");
    PsiElement element = myFixture.getElementAtCaret();
    assertInstanceOf(element, ErlangQVar.class);
    new ErlangInlineVariableHandler().inlineElement(myFixture.getProject(), myFixture.getEditor(), element);
    myFixture.checkResultByFile(testName + "-after.erl");
  }

  private void doTestRefused() {
    String testName = getTestName(true);
    myFixture.configureByFile(testName + ".erl");
    PsiElement element = myFixture.getElementAtCaret();
    assertInstanceOf(element, ErlangQVar.class);
    try {
      new ErlangInlineVariableHandler().inlineElement(myFixture.getProject(), myFixture.getEditor(), element);
      fail("The refactoring should be refused");
    }
    catch (CommonRefactoringUtil.RefactoringErrorHintException e) {
      assertEquals("Cannot perform 'inline variable': variable is bound in a pattern.", e.getMessage());
    }
    myFixture.checkResultByFile(testName + ".erl");
  }
}
