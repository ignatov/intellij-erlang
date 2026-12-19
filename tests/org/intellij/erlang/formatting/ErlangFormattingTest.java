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

package org.intellij.erlang.formatting;

import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.editor.LogicalPosition;
import com.intellij.openapi.util.TextRange;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.psi.codeStyle.CodeStyleManager;
import com.intellij.psi.codeStyle.CodeStyleSettings;
import com.intellij.psi.codeStyle.CodeStyleSettingsManager;
import com.intellij.psi.codeStyle.CommonCodeStyleSettings;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.ErlangLanguage;
import org.intellij.erlang.formatter.settings.ErlangCodeStyleSettings;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.io.File;

public class ErlangFormattingTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final boolean OVERRIDE_TEST_DATA = false;

  private static final String PARASITE_INFIX = "Parasite";
  private static final String INDENT_RELATIVE_OFF_SUFFIX = "__IR_OFF";

  private CodeStyleSettings myTemporarySettings;

  private void doTest() throws Exception { doTest(true);  }
  private void doEnterTest() throws Exception { doTest(false); }

  private void doTest(boolean format) throws Exception {
    boolean parasite = isParasite();
    String appendix = parasite ? "\nfoo() -> ok." : "";

    String inputFile = getInputFileName();
    String inputText = FileUtil.loadFile(new File(getTestDataPath() + inputFile)) + appendix;
    myFixture.configureByText(inputFile, inputText);

    if (format) {
      WriteCommandAction.runWriteCommandAction(myFixture.getProject(), () -> {
        CodeStyleManager.getInstance(getProject()).reformat(myFixture.getFile());
      });
    }
    else {
      myFixture.type('\n');
    }

    File outputFile = new File(myFixture.getTestDataPath() + "/" + getExpectedOutputFileName());
    if (!outputFile.exists()) {
      FileUtil.writeToFile(outputFile, "");
      //noinspection UseOfSystemOutOrSystemErr
      System.err.println("Output file " + outputFile.getPath() + " doesn't exist. It was created.");
    }
    String expectedResultText = FileUtil.loadFile(outputFile, true) + appendix;

    //noinspection PointlessBooleanExpression,ConstantConditions
    if (OVERRIDE_TEST_DATA && !parasite) {
      String resultText = myFixture.getFile().getText();
      if (expectedResultText.contains("<caret>")) {
        LogicalPosition caretPosition = myFixture.getEditor().getCaretModel().getPrimaryCaret().getLogicalPosition();
        int offset = StringUtil.lineColToOffset(resultText, caretPosition.line, caretPosition.column);
        assertTrue(offset >= 0);
        resultText = TextRange.from(offset, 0).replace(resultText, "<caret>");
      }
      FileUtil.writeToFile(outputFile, resultText);
    }
    else {
      myFixture.checkResult(expectedResultText);
    }
  }

  private String getInputFileName() {
    return StringUtil.trimEnd(getTestName(true).replace(PARASITE_INFIX, ""), INDENT_RELATIVE_OFF_SUFFIX) + ".erl";
  }

  private String getExpectedOutputFileName() {
    return getTestName(true).replace(PARASITE_INFIX, "") + "-after.erl";
  }

  private boolean isParasite() {
    return StringUtil.contains(getTestName(true), PARASITE_INFIX);
  }

  public void test48()     throws Exception { doTest(); }
  public void test52()     throws Exception { doTest(); }
  public void test53()     throws Exception { doTest(); }
  public void test67()     throws Exception { doTest(); }
  public void test71()     throws Exception { doTest(); }
  public void test75()     throws Exception { doTest(); }
  public void test82()     throws Exception { doTest(); }
  public void test95()     throws Exception { doTest(); }
  public void test116()    throws Exception { doTest(); }
  public void test118()    throws Exception { doTest(); }
  public void test136()    throws Exception { doTest(); }
  public void test137()    throws Exception { doTest(); }
  public void test141()    throws Exception { doTest(); }
  public void test125()    throws Exception { doTest(); }
  public void test171()    throws Exception { doTest(); }
  public void test191()    throws Exception { doTest(); }
  public void testSimple() throws Exception { doTest(); }
  public void testCaseEx() throws Exception { doTest(); }
  public void test288()    throws Exception { doTest(); }
  public void test299()    throws Exception { doTest(); }
  public void test305()    throws Exception { doTest(); }
  public void test350()    throws Exception { doTest(); }
  public void test351()    throws Exception { doTest(); }
  public void test222()          throws Exception { doTest(); }
  public void test222__IR_OFF()  throws Exception { doTest(); }
  public void test273()    throws Exception { getErlangSettings().ALIGN_GUARDS = true; doTest(); }
  public void test379()    throws Exception { setUpCommaFirst(); doTest(); }
  public void testLineCommentAddSpace() throws Exception {
    getCommonSettings().LINE_COMMENT_ADD_SPACE_ON_REFORMAT = true;
    doTest();
  }
  public void test433()    throws Exception { getErlangSettings().ALIGN_FUN_CLAUSES = true; doTest(); }
  public void test434()    throws Exception { alignBlocks(); doTest(); }
  public void test451()    throws Exception { getErlangSettings().ALIGN_RECORD_FIELD_ASSIGNMENTS = true; setUpCommaFirst(); doTest(); }
  public void test444()    throws Exception { alignBlocks(); doTest(); }
  public void test478()    throws Exception { doTest(); }
  public void test754()    throws Exception { doTest(); }
  public void test778()    throws Exception { setUpCommaFirst(); doTest(); }
  public void test778CommaFirst()   throws Exception { setUpCommaFirst(); doTest(); }
  public void test778RecordFields() throws Exception { getErlangSettings().ALIGN_RECORD_FIELD_ASSIGNMENTS = true; setUpCommaFirst(); doTest(); }
  public void test830()    throws Exception { setUpFunctionParametersWrapIfLong(); doTest(); }
  public void test830Fun() throws Exception { setUpFunctionParametersWrapIfLong(); doTest(); }
  public void test830CommaFirst() throws Exception { setUpCommaFirst(); setUpFunctionParametersWrapIfLong(); doTest(); }
  public void test830AlignFunClauses() throws Exception {
    getErlangSettings().ALIGN_FUN_CLAUSES = true;
    getCommonSettings().METHOD_PARAMETERS_WRAP = CommonCodeStyleSettings.WRAP_ALWAYS;
    doTest();
  }
  public void test830CommaFirstBroken() throws Exception {
    setUpCommaFirst();
    getCommonSettings().METHOD_PARAMETERS_WRAP = CommonCodeStyleSettings.WRAP_ALWAYS;
    doTest();
  }
  public void test830FunArgument() throws Exception {
    alignBlocks();
    getCommonSettings().RIGHT_MARGIN = 40;
    getCommonSettings().METHOD_PARAMETERS_WRAP = CommonCodeStyleSettings.WRAP_ALWAYS;
    doTest();
  }
  public void test830CommaFirstFunArgument() throws Exception { setUpCommaFirst(); setUpFunctionParametersWrapIfLong(); doTest(); }

  public void test897() throws Exception {
    ErlangCodeStyleSettings erlangSettings = getErlangSettings();
    erlangSettings.ALIGN_MULTILINE_BLOCK = true;
    erlangSettings.ALIGN_GUARDS = true;
    CodeStyleSettings.IndentOptions indentOptions = myTemporarySettings.getIndentOptions(ErlangFileType.MODULE);
    assertNotNull(indentOptions);
    indentOptions.TAB_SIZE = 8;
    indentOptions.INDENT_SIZE = 4;
    indentOptions.CONTINUATION_INDENT_SIZE = 8;
    doTest();
  }

  public void testGuardIndent() throws Exception {
    getErlangSettings().GUARD_INDENT_SIZE = 2;
    setIndentSize(4);
    doTest();
  }

  public void testGuardIndentDefault() throws Exception {
    setIndentSize(4);
    doTest();
  }

  public void testGuardIndentMacroArgument() throws Exception {
    getErlangSettings().GUARD_INDENT_SIZE = 2;
    setIndentSize(4);
    doTest();
  }

  public void testGuardIndentEnter() throws Exception {
    getErlangSettings().GUARD_INDENT_SIZE = 2;
    setIndentSize(4);
    doEnterTest();
  }

  public void testGuardIndentEnterCase() throws Exception {
    getErlangSettings().GUARD_INDENT_SIZE = 2;
    setIndentSize(4);
    doEnterTest();
  }

  private void setIndentSize(int indentSize) {
    CodeStyleSettings.IndentOptions indentOptions = myTemporarySettings.getIndentOptions(ErlangFileType.MODULE);
    assertNotNull(indentOptions);
    indentOptions.INDENT_SIZE = indentSize;
  }

  public void test292() throws Exception {
    ErlangCodeStyleSettings erlangSettings = getErlangSettings();
    erlangSettings.ALIGN_MULTILINE_BLOCK = true;
    erlangSettings.NEW_LINE_BEFORE_COMMA = true;
    erlangSettings.SPACE_AROUND_OR_IN_LISTS = false;
    doTest();
  }

  public void testAligned() throws Exception {
    alignBlocks();
    doTest();
  }

  public void testFunctionClausesAligned() throws Exception {
    getErlangSettings().ALIGN_FUNCTION_CLAUSES = true;
    doTest();
  }

  public void testFunctionClausesAlignedSecondReformatChangesNothing() throws Exception {
    getErlangSettings().ALIGN_FUNCTION_CLAUSES = true;
    getCommonSettings().RIGHT_MARGIN = 40;
    String inputFile = "functionClausesAlignedWrapped.erl";
    myFixture.configureByText(inputFile, FileUtil.loadFile(new File(getTestDataPath() + inputFile)));
    Runnable reformat = () -> WriteCommandAction.runWriteCommandAction(myFixture.getProject(), () -> {
      CodeStyleManager.getInstance(getProject()).reformat(myFixture.getFile());
    });
    reformat.run();
    String first = myFixture.getEditor().getDocument().getText();
    String clause = first.substring(first.indexOf("f(a)"));
    assertTrue("the f(a) clause was not wrapped:\n" + first, StringUtil.countNewLines(clause.trim()) > 0);
    reformat.run();
    String second = myFixture.getEditor().getDocument().getText();
    assertEquals(first, second);
  }

  public void testFunctionClausesAlignedMargin() throws Exception {
    getErlangSettings().ALIGN_FUNCTION_CLAUSES = true;
    getCommonSettings().RIGHT_MARGIN = 40;
    doTestAndReformatAgain();
  }

  public void testFunctionClausesAlignedMarginForceExceptOneLine() throws Exception {
    getErlangSettings().ALIGN_FUNCTION_CLAUSES = true;
    getErlangSettings().NEW_LINE_AFTER_ARROW = ErlangCodeStyleSettings.NewLineAfterArrow.FORCE_EXCEPT_ONE_LINE_CLAUSES;
    getCommonSettings().RIGHT_MARGIN = 40;
    doTestAndReformatAgain();
  }

  public void testFunctionClausesAlignedExtraSpaces() throws Exception {
    getErlangSettings().ALIGN_FUNCTION_CLAUSES = true;
    getCommonSettings().RIGHT_MARGIN = 40;
    doTestAndReformatAgain();
  }

  public void testFunctionClausesAlignedExtraSpacesForceExceptOneLine() throws Exception {
    getErlangSettings().ALIGN_FUNCTION_CLAUSES = true;
    getErlangSettings().NEW_LINE_AFTER_ARROW = ErlangCodeStyleSettings.NewLineAfterArrow.FORCE_EXCEPT_ONE_LINE_CLAUSES;
    getCommonSettings().RIGHT_MARGIN = 40;
    doTestAndReformatAgain();
  }

  public void testFunctionClausesAlignedMissingSpaces() throws Exception {
    getErlangSettings().ALIGN_FUNCTION_CLAUSES = true;
    getCommonSettings().RIGHT_MARGIN = 40;
    doTestAndReformatAgain();
  }

  public void testFunctionClausesAlignedMissingSpacesForceExceptOneLine() throws Exception {
    getErlangSettings().ALIGN_FUNCTION_CLAUSES = true;
    getErlangSettings().NEW_LINE_AFTER_ARROW = ErlangCodeStyleSettings.NewLineAfterArrow.FORCE_EXCEPT_ONE_LINE_CLAUSES;
    getCommonSettings().RIGHT_MARGIN = 40;
    doTestAndReformatAgain();
  }

  public void testFunctionClausesAlignedDoNotWrap() throws Exception {
    getErlangSettings().ALIGN_FUNCTION_CLAUSES = true;
    getErlangSettings().EXPRESSION_IN_CLAUSE_WRAP = CommonCodeStyleSettings.DO_NOT_WRAP;
    getCommonSettings().RIGHT_MARGIN = 40;
    doTestAndReformatAgain();
  }

  public void testFunctionClausesAlignedOperators() throws Exception {
    getErlangSettings().ALIGN_FUNCTION_CLAUSES = true;
    getCommonSettings().RIGHT_MARGIN = 40;
    doTestAndReformatAgain();
  }

  public void testFunctionClausesAlignedOperatorsForceExceptOneLine() throws Exception {
    getErlangSettings().ALIGN_FUNCTION_CLAUSES = true;
    getErlangSettings().NEW_LINE_AFTER_ARROW = ErlangCodeStyleSettings.NewLineAfterArrow.FORCE_EXCEPT_ONE_LINE_CLAUSES;
    getCommonSettings().RIGHT_MARGIN = 40;
    doTestAndReformatAgain();
  }

  public void testFunctionClausesAlignedOperatorsWide() throws Exception {
    getErlangSettings().ALIGN_FUNCTION_CLAUSES = true;
    getCommonSettings().RIGHT_MARGIN = 120;
    doTestAndReformatAgain();
  }

  public void testFunctionClausesAlignedMultiLineHead() throws Exception {
    getErlangSettings().ALIGN_FUNCTION_CLAUSES = true;
    getCommonSettings().RIGHT_MARGIN = 40;
    doTestAndReformatAgain();
  }

  private void doTestAndReformatAgain() throws Exception {
    doTest();
    String first = myFixture.getFile().getText();
    WriteCommandAction.runWriteCommandAction(myFixture.getProject(), () -> {
      CodeStyleManager.getInstance(getProject()).reformat(myFixture.getFile());
    });
    assertEquals(first, myFixture.getFile().getText());
  }

  public void testKeepCommentAtTheFirstLine() throws Exception {
    getCommonSettings().KEEP_FIRST_COLUMN_COMMENT = true;
    doTest();
  }

  public void testNotKeepCommentAtTheFirstLine() throws Exception {
    getCommonSettings().KEEP_FIRST_COLUMN_COMMENT = false;
    doTest();
  }

  public void testNewLineAfterArrow1() throws Exception {
    getErlangSettings().NEW_LINE_AFTER_ARROW = ErlangCodeStyleSettings.NewLineAfterArrow.FORCE;
    doTest();
  }
  public void testNewLineAfterArrow2() throws Exception {
    getErlangSettings().NEW_LINE_AFTER_ARROW = ErlangCodeStyleSettings.NewLineAfterArrow.FORCE_EXCEPT_ONE_LINE_CLAUSES;
    doTest();
  }

  public void testUniformBinaryExpressionsStyle() throws Exception {
    getErlangSettings().UNIFORM_BINARY_EXPRESSIONS = true;
    alignBlocks();
    doTest();
  }

  public void testAssignmentSpacesOffBinaryComprehension() throws Exception {
    getCommonSettings().SPACE_AROUND_ASSIGNMENT_OPERATORS = false;
    doTest();
  }

  public void testAssignmentSpacesOffBinaryComparison() throws Exception {
    getCommonSettings().SPACE_AROUND_ASSIGNMENT_OPERATORS = false;
    doTest();
  }

  public void testRecordEqSpacesOffBinaryComprehension() throws Exception {
    getErlangSettings().SPACE_AROUND_EQ_IN_RECORDS = false;
    doTest();
  }

  public void testEqSpacesOffOtherRightSides() throws Exception {
    getCommonSettings().SPACE_AROUND_ASSIGNMENT_OPERATORS = false;
    getErlangSettings().SPACE_AROUND_EQ_IN_RECORDS = false;
    doTest();
  }

  public void testAdditiveSpacesOffKeepsUnaryOperatorApart() throws Exception {
    getCommonSettings().SPACE_AROUND_ADDITIVE_OPERATORS = false;
    doTest();
  }

  public void testLogicalSpacesOffKeepsUnaryMinusAndBinaryApart() throws Exception {
    getCommonSettings().SPACE_AROUND_LOGICAL_OPERATORS = false;
    doTest();
  }

  public void testLogicalSpacesOffKeepsWordOperatorsApart() throws Exception {
    getCommonSettings().SPACE_AROUND_LOGICAL_OPERATORS = false;
    doTest();
  }

  public void testLogicalSpacesOffUniformKeepsWordOperatorsApart() throws Exception {
    getCommonSettings().SPACE_AROUND_LOGICAL_OPERATORS = false;
    getErlangSettings().UNIFORM_BINARY_EXPRESSIONS = true;
    doTest();
  }

  public void testUniformBinaryExpressionsOperatorSpacing() throws Exception {
    getErlangSettings().UNIFORM_BINARY_EXPRESSIONS = true;
    doTest();
  }

  public void testUniformBinaryExpressionsOffOperatorSpacing() throws Exception { doTest(); }

  public void testUniformBinaryExpressionsOperatorSpacesOff() throws Exception {
    getErlangSettings().UNIFORM_BINARY_EXPRESSIONS = true;
    getCommonSettings().SPACE_AROUND_ADDITIVE_OPERATORS = false;
    getCommonSettings().SPACE_AROUND_MULTIPLICATIVE_OPERATORS = false;
    doTest();
  }

  public void testFunctionClause() throws Exception { doEnterTest(); }


  public void testIf1() throws Exception { doEnterTest(); }
  public void testIf2() throws Exception { doEnterTest(); }
  public void testIf3() throws Exception { doEnterTest(); }

  public void testIfParasite1() throws Exception { doEnterTest(); }
  public void testIfParasite2() throws Exception { doEnterTest(); }
  public void testIfParasite3() throws Exception { doEnterTest(); }

  public void testBindIf()                    throws Exception { doEnterTest(); }
  public void testBindIfFirstClause()         throws Exception { doEnterTest(); }
  public void testBindIfLastClause()          throws Exception { doEnterTest(); }

  public void testBindIf__IR_OFF()            throws Exception { doEnterTest(); }
  public void testBindIfFirstClause__IR_OFF() throws Exception { doEnterTest(); }
  public void testBindIfLastClause__IR_OFF()  throws Exception { doEnterTest(); }

  public void testBindIfParasite()            throws Exception { doEnterTest(); }
  public void testBindIfFirstClauseParasite() throws Exception { doEnterTest(); }
  public void testBindIfLastClauseParasite()  throws Exception { doEnterTest(); }

  public void testBindIfParasite__IR_OFF()            throws Exception { doEnterTest(); }
  public void testBindIfFirstClauseParasite__IR_OFF() throws Exception { doEnterTest(); }
  public void testBindIfLastClauseParasite__IR_OFF()  throws Exception { doEnterTest(); }


  public void testTry1() throws Exception { doEnterTest(); }
  public void testTry2() throws Exception { doEnterTest(); }
  public void testTry3() throws Exception { doEnterTest(); }
  public void testTry4() throws Exception { doEnterTest(); }
  public void testTry5() throws Exception { doEnterTest(); }
  public void testTryOfTwoClausesCatch() throws Exception { doEnterTest(); }
  public void testTryOfCatchAfter() throws Exception { doEnterTest(); }
  public void testTryBodyComma() throws Exception { doEnterTest(); }
  public void testEndAfterCommaEnter()                     throws Exception { doEnterTest(); }
  public void testEndAfterCommaNotRelativeEnter__IR_OFF()  throws Exception { doEnterTest(); }
  public void testEndAfterCommaIndentSizeEnter()           throws Exception { setIndentSize(4); doEnterTest(); }
  public void testTryBodyComma2() throws Exception { doEnterTest(); }
  public void testTryBodySameLineComma() throws Exception { doEnterTest(); }
  public void testTryBodySameLineComma2() throws Exception { doEnterTest(); }

  public void testTryParasite1() throws Exception { doEnterTest(); }
  public void testTryParasite2() throws Exception { doEnterTest(); }
  public void testTryParasite3() throws Exception { doEnterTest(); }
  public void testTryParasite4() throws Exception { doEnterTest(); }
  public void testTryParasite5() throws Exception { doEnterTest(); }
  public void testTryBodyCommaParasite() throws Exception { doEnterTest(); }
  public void testTryBodySameLineCommaParasite() throws Exception { doEnterTest(); }

  public void testBindTry()                 throws Exception { doEnterTest(); }
  public void testBindTryExpr()             throws Exception { doEnterTest(); }
  public void testBindTryCatch()            throws Exception { doEnterTest(); }
  public void testBindTryFirstCatchClause() throws Exception { doEnterTest(); }
  public void testBindTryLastCatchClause()  throws Exception { doEnterTest(); }

  public void testBindTry__IR_OFF()                 throws Exception { doEnterTest(); }
  public void testBindTryExpr__IR_OFF()             throws Exception { doEnterTest(); }
  public void testBindTryCatch__IR_OFF()            throws Exception { doEnterTest(); }
  public void testBindTryFirstCatchClause__IR_OFF() throws Exception { doEnterTest(); }
  public void testBindTryLastCatchClause__IR_OFF()  throws Exception { doEnterTest(); }

  public void testBindTryParasite()                 throws Exception { doEnterTest(); }
  public void testBindTryExprParasite()             throws Exception { doEnterTest(); }
  public void testBindTryCatchParasite()            throws Exception { doEnterTest(); }
  public void testBindTryFirstCatchClauseParasite() throws Exception { doEnterTest(); }
  public void testBindTryLastCatchClauseParasite()  throws Exception { doEnterTest(); }

  public void testBindTryParasite__IR_OFF()                 throws Exception { doEnterTest(); }
  public void testBindTryExprParasite__IR_OFF()             throws Exception { doEnterTest(); }
  public void testBindTryCatchParasite__IR_OFF()            throws Exception { doEnterTest(); }
  public void testBindTryFirstCatchClauseParasite__IR_OFF() throws Exception { doEnterTest(); }
  public void testBindTryLastCatchClauseParasite__IR_OFF()  throws Exception { doEnterTest(); }

  public void testMaybe1() throws Exception { doEnterTest(); }
  public void testMaybe2() throws Exception { doEnterTest(); }
  public void testMaybe3() throws Exception { doEnterTest(); }
  public void testMaybe4() throws Exception { doEnterTest(); }
  public void testMaybe5() throws Exception { doEnterTest(); }

  public void testMaybeParasite1() throws Exception { doEnterTest(); }
  public void testMaybeParasite2() throws Exception { doEnterTest(); }
  public void testMaybeParasite3() throws Exception { doEnterTest(); }
  public void testMaybeParasite4() throws Exception { doEnterTest(); }
  public void testMaybeParasite5() throws Exception { doEnterTest(); }

  public void testBindMaybe()                throws Exception { doEnterTest(); }
  public void testBindMaybeElse()            throws Exception { doEnterTest(); }
  public void testBindMaybeFirstElseClause() throws Exception { doEnterTest(); }
  public void testBindMaybeLastElseClause()  throws Exception { doEnterTest(); }

  public void testBindMaybe__IR_OFF()                throws Exception { doEnterTest(); }
  public void testBindMaybeElse__IR_OFF()            throws Exception { doEnterTest(); }
  public void testBindMaybeFirstElseClause__IR_OFF() throws Exception { doEnterTest(); }
  public void testBindMaybeLastElseClause__IR_OFF()  throws Exception { doEnterTest(); }

  public void testBindMaybeParasite()                throws Exception { doEnterTest(); }
  public void testBindMaybeElseParasite()            throws Exception { doEnterTest(); }
  public void testBindMaybeFirstElseClauseParasite() throws Exception { doEnterTest(); }
  public void testBindMaybeLastElseClauseParasite()  throws Exception { doEnterTest(); }

  public void testBindMaybeParasite__IR_OFF()                throws Exception { doEnterTest(); }
  public void testBindMaybeElseParasite__IR_OFF()            throws Exception { doEnterTest(); }
  public void testBindMaybeFirstElseClauseParasite__IR_OFF() throws Exception { doEnterTest(); }
  public void testBindMaybeLastElseClauseParasite__IR_OFF()  throws Exception { doEnterTest(); }

  public void testCase1() throws Exception { doEnterTest(); }
  public void testCase2() throws Exception { doEnterTest(); }
  public void testCase3() throws Exception { doEnterTest(); }
  public void testCase4() throws Exception { doEnterTest(); }

  public void testCaseParasite1() throws Exception { doEnterTest(); }
  public void testCaseParasite2() throws Exception { doEnterTest(); }
  public void testCaseParasite3() throws Exception { doEnterTest(); }
  public void testCaseParasite4() throws Exception { doEnterTest(); }

  public void testBindCase()              throws Exception { doEnterTest(); }
  public void testBindCaseExpr()          throws Exception { doEnterTest(); }
  public void testBindCaseOf()            throws Exception { doEnterTest(); }
  public void testBindCaseOfFirstClause() throws Exception { doEnterTest(); }
  public void testBindCaseOfLastClause()  throws Exception { doEnterTest(); }

  public void testBindCase__IR_OFF()              throws Exception { doEnterTest(); }
  public void testBindCaseExpr__IR_OFF()          throws Exception { doEnterTest(); }
  public void testBindCaseOf__IR_OFF()            throws Exception { doEnterTest(); }
  public void testBindCaseOfFirstClause__IR_OFF() throws Exception { doEnterTest(); }
  public void testBindCaseOfLastClause__IR_OFF()  throws Exception { doEnterTest(); }

  public void testBindCaseParasite()              throws Exception { doEnterTest(); }
  public void testBindCaseExprParasite()          throws Exception { doEnterTest(); }
  public void testBindCaseOfParasite()            throws Exception { doEnterTest(); }
  public void testBindCaseOfFirstClauseParasite() throws Exception { doEnterTest(); }
  public void testBindCaseOfLastClauseParasite()  throws Exception { doEnterTest(); }

  public void testBindCaseParasite__IR_OFF()              throws Exception { doEnterTest(); }
  public void testBindCaseExprParasite__IR_OFF()          throws Exception { doEnterTest(); }
  public void testBindCaseOfParasite__IR_OFF()            throws Exception { doEnterTest(); }
  public void testBindCaseOfFirstClauseParasite__IR_OFF() throws Exception { doEnterTest(); }
  public void testBindCaseOfLastClauseParasite__IR_OFF()  throws Exception { doEnterTest(); }


  public void testReceive() throws Exception { doTest(); }
  public void testReceive1() throws Exception { doEnterTest(); }
  public void testReceive2() throws Exception { doEnterTest(); }
  public void testReceive3() throws Exception { doEnterTest(); }
  public void testReceive4() throws Exception { doEnterTest(); }
  public void testReceive5() throws Exception { doEnterTest(); }
  public void testReceive6() throws Exception { doEnterTest(); }
  public void testReceive7() throws Exception { doEnterTest(); }
  public void testReceiveThreeClausesAfter() throws Exception { doEnterTest(); }

  public void testReceiveParasite1() throws Exception { doEnterTest(); }
  public void testReceiveParasite2() throws Exception { doEnterTest(); }
  public void testReceiveParasite3() throws Exception { doEnterTest(); }
  public void testReceiveParasite4() throws Exception { doEnterTest(); }
  public void testReceiveParasite5() throws Exception { doEnterTest(); }
  public void testReceiveParasite6() throws Exception { doEnterTest(); }
  public void testReceiveParasite7() throws Exception { doEnterTest(); }

  public void testBindReceive()            throws Exception { doEnterTest(); }
  public void testBindReceiveFirstClause() throws Exception { doEnterTest(); }
  public void testBindReceiveLastClause()  throws Exception { doEnterTest(); }
  public void testBindReceiveAfter()       throws Exception { doEnterTest(); }
  public void testBindReceiveAfterClause() throws Exception { doEnterTest(); }

  public void testBindReceive__IR_OFF()            throws Exception { doEnterTest(); }
  public void testBindReceiveFirstClause__IR_OFF() throws Exception { doEnterTest(); }
  public void testBindReceiveLastClause__IR_OFF()  throws Exception { doEnterTest(); }
  public void testBindReceiveAfter__IR_OFF()       throws Exception { doEnterTest(); }
  public void testBindReceiveAfterClause__IR_OFF() throws Exception { doEnterTest(); }

  public void testBindReceiveParasite()            throws Exception { doEnterTest(); }
  public void testBindReceiveFirstClauseParasite() throws Exception { doEnterTest(); }
  public void testBindReceiveLastClauseParasite()  throws Exception { doEnterTest(); }
  public void testBindReceiveAfterParasite()       throws Exception { doEnterTest(); }
  public void testBindReceiveAfterClauseParasite() throws Exception { doEnterTest(); }

  public void testBindReceiveParasite__IR_OFF()            throws Exception { doEnterTest(); }
  public void testBindReceiveFirstClauseParasite__IR_OFF() throws Exception { doEnterTest(); }
  public void testBindReceiveLastClauseParasite__IR_OFF()  throws Exception { doEnterTest(); }
  public void testBindReceiveAfterParasite__IR_OFF()       throws Exception { doEnterTest(); }
  public void testBindReceiveAfterClauseParasite__IR_OFF() throws Exception { doEnterTest(); }


  public void testBegin1() throws Exception { doEnterTest(); }
  public void testBegin2() throws Exception { doEnterTest(); }
  public void testBegin3() throws Exception { doEnterTest(); }

  public void testBeginParasite1() throws Exception { doEnterTest(); }
  public void testBeginParasite2() throws Exception { doEnterTest(); }
  public void testBeginParasite3() throws Exception { doEnterTest(); }

  public void testBindBegin()     throws Exception { doEnterTest(); }
  public void testBindBeginExpr() throws Exception { doEnterTest(); }

  public void testBindBegin__IR_OFF()     throws Exception { doEnterTest(); }
  public void testBindBeginExpr__IR_OFF() throws Exception { doEnterTest(); }

  public void testBindBeginParasite()     throws Exception { doEnterTest(); }
  public void testBindBeginExprParasite() throws Exception { doEnterTest(); }

  public void testBindBeginParasite__IR_OFF()     throws Exception { doEnterTest(); }
  public void testBindBeginExprParasite__IR_OFF() throws Exception { doEnterTest(); }


  public void testRecordFields1()                             throws Exception { doEnterTest(); }
  public void testRecordFields2()                             throws Exception { doEnterTest(); }
  public void testRecordExpressionEmpty()                     throws Exception { doEnterTest(); }
  public void testRecordExpressionBeforeFieldAssignment()     throws Exception { doEnterTest(); }
  public void testRecordExpressionAfterFirstFieldAssignment() throws Exception { doEnterTest(); }
  public void testRecordExpressionAfterLastFieldAssignment()  throws Exception { doEnterTest(); }


  public void testMapTupleEmpty()            throws Exception { doEnterTest(); }
  public void testMapTupleBeforeFirstEntry() throws Exception { doEnterTest(); }
  public void testMapTupleAfterFirstEntry()  throws Exception { doEnterTest(); }
  public void testMapTupleAfterLastEntry()   throws Exception { doEnterTest(); }

  public void testMapAssocSpacing() throws Exception {
    ErlangCodeStyleSettings erlangSettings = getErlangSettings();
    boolean prev = erlangSettings.SPACE_AROUND_ARROW;
    try {
      erlangSettings.SPACE_AROUND_ARROW = true;
      doTest();
    } finally {
      erlangSettings.SPACE_AROUND_ARROW = prev;
    }
  }


  public void testFunExpression() throws Exception { doTest(); }
  public void testFunExpression1() throws Exception { doEnterTest(); }
  public void testFunExpression2() throws Exception { doEnterTest(); }
  public void testFunExpression3() throws Exception { doEnterTest(); }
  public void testFunExpression4() throws Exception { doEnterTest(); }

  public void testFunExpressionParasite1() throws Exception { doEnterTest(); }
  public void testFunExpressionParasite2() throws Exception { doEnterTest(); }
  public void testFunExpressionParasite3() throws Exception { doEnterTest(); }
  public void testFunExpressionParasite4() throws Exception { doEnterTest(); }

  public void testBindFunExpression()            throws Exception { doEnterTest(); }
  public void testBindFunExpressionFirstClause() throws Exception { doEnterTest(); }
  public void testBindFunExpressionLastClause()  throws Exception { doEnterTest(); }

  public void testBindFunExpression__IR_OFF()            throws Exception { doEnterTest(); }
  public void testBindFunExpressionFirstClause__IR_OFF() throws Exception { doEnterTest(); }
  public void testBindFunExpressionLastClause__IR_OFF()  throws Exception { doEnterTest(); }

  public void testBindFunExpressionParasite()            throws Exception { doEnterTest(); }
  public void testBindFunExpressionFirstClauseParasite() throws Exception { doEnterTest(); }
  public void testBindFunExpressionLastClauseParasite()  throws Exception { doEnterTest(); }

  public void testBindFunExpressionParasite__IR_OFF()            throws Exception { doEnterTest(); }
  public void testBindFunExpressionFirstClauseParasite__IR_OFF() throws Exception { doEnterTest(); }
  public void testBindFunExpressionLastClauseParasite__IR_OFF()  throws Exception { doEnterTest(); }

  public void testFunBodyAfterAssignment()         throws Exception { doTest(); }
  public void testFunBodyAfterAssignment__IR_OFF() throws Exception { doTest(); }

  public void testBindFunExpressionInline()                throws Exception { doEnterTest(); }
  public void testBindFunExpressionInlineBody()            throws Exception { doEnterTest(); }
  public void testBindFunExpressionInlineBodyBeforeEnd()   throws Exception { doEnterTest(); }
  public void testBindFunExpressionInlineBodyComma()       throws Exception { doEnterTest(); }
  public void testBindFunExpressionInlineFirstClause()     throws Exception { doEnterTest(); }
  public void testFunArgumentInline()                      throws Exception { doEnterTest(); }
  public void testFunArgumentInlineBody()                  throws Exception { doEnterTest(); }
  public void testBindFunExpressionInline__IR_OFF()        throws Exception { doEnterTest(); }

  public void testBindFunExpressionInlineBodyParasite()        throws Exception { doEnterTest(); }
  public void testBindFunExpressionInlineFirstClauseParasite() throws Exception { doEnterTest(); }


  public void testFunCallNoArgs()         throws Exception{ doEnterTest(); }
  public void testFunCallBeforeFirstArg() throws Exception{ doEnterTest(); }
  public void testFunCallAfterComma()     throws Exception{ doEnterTest(); }


  public void testFunArgsEmpty()       throws Exception { doEnterTest(); }
  public void testFunArgsBeforeFirst() throws Exception { doEnterTest(); }
  public void testFunArgsAfterFirst()  throws Exception { doEnterTest(); }
  public void testFunArgsAfterLast()   throws Exception { doEnterTest(); }


  public void testListComprehensionBeforeExpression() throws Exception { doEnterTest(); }
  public void testListComprehensionAfterExpression()  throws Exception { doEnterTest(); }
  public void testListComprehensionAfterOrOr()        throws Exception { doEnterTest(); }
  public void testListComprehensionAfterFirstExpr()   throws Exception { doEnterTest(); }
  public void testListComprehensionAfterLastExpr()    throws Exception { doEnterTest(); }

  public void testBinaryComprehensionBeforeExpression() throws Exception { doEnterTest(); }
  public void testBinaryComprehensionAfterExpression()  throws Exception { doEnterTest(); }
  public void testBinaryComprehensionAfterOrOr()        throws Exception { doEnterTest(); }
  public void testBinaryComprehensionAfterFirstExpr()   throws Exception { doEnterTest(); }
  public void testBinaryComprehensionAfterLastExpr()    throws Exception { doEnterTest(); }

  public void testMapComprehensionBeforeExpression() throws Exception { doEnterTest(); }
  public void testMapComprehensionAfterExpression()  throws Exception { doEnterTest(); }
  public void testMapComprehensionAfterOrOr()        throws Exception { doEnterTest(); }
  public void testMapComprehensionAfterFirstExpr()   throws Exception { doEnterTest(); }
  public void testMapComprehensionAfterLastExpr()    throws Exception { doEnterTest(); }
  
  public void testListAlignOnEnter()                 throws Exception { alignBlocks(); doEnterTest(); }
  public void testListAlignOnEnterBeforeBracket()    throws Exception { alignBlocks(); doEnterTest(); }
  public void testExportAlignOnEnter()               throws Exception { alignBlocks(); doEnterTest(); }
  public void testExportTypeAlignOnEnter()           throws Exception { alignBlocks(); doEnterTest(); }
  public void testExportOnEnter()                    throws Exception { doEnterTest(); }

  public void testCommaFirstEnterRecords() throws Exception { setUpCommaFirst(); doEnterTest(); }
  public void testCommaFirstEnterExport()  throws Exception { setUpCommaFirst(); doEnterTest(); }

  public void testCommaFirstEnter()        throws Exception { setUpCommaFirst(); doEnterTest(); }
  public void testCommaFirstEnter2()       throws Exception { setUpCommaFirst(); doEnterTest(); }
  public void testNamedFunExpr()   throws Exception { doTest(); }

  public void testComprehensions() throws Exception { doTest(); }
  public void testStrictGeneratorSpaces() throws Exception { doTest(); }

  public void testStrictGeneratorSpacesOff() throws Exception {
    getErlangSettings().SPACE_AROUND_LEFT_ARROW = false;
    doTest();
  }

  public void testIfAttribute()    throws Exception { doTest(); }

  public void testSpecArgumentTypeUnion()        throws Exception { doTest(); }
  public void testSpecArgumentTypeUnionAligned() throws Exception { alignBlocks(); doTest(); }
  public void testTypeUnion()                    throws Exception { doTest(); }
  public void testSpecReturnTypeUnion()          throws Exception { doTest(); }
  public void testTypeUnionStartingLine()        throws Exception { doTest(); }
  public void testTypeUnionBodyOnNewLine()       throws Exception { doTest(); }
  public void testTypeUnionNotFirstAligned()     throws Exception { alignBlocks(); doTest(); }
  public void testTypeUnionNestedAligned()       throws Exception { alignBlocks(); doTest(); }
  public void testTypeUnionNewLineAfterArrow()   throws Exception {
    getErlangSettings().NEW_LINE_AFTER_ARROW = ErlangCodeStyleSettings.NewLineAfterArrow.FORCE;
    doTest();
  }

  public void testTerminatorOnOwnLine() throws Exception { doTest(); }
  public void testTerminatorOnOwnLineInCase() throws Exception { doTest(); }
  public void testTerminatorOnOwnLineInCase__IR_OFF() throws Exception { doTest(); }

  public void testTerminatorOnOwnLineSameLine() throws Exception { doTest(); }
  public void testTerminatorOnOwnLineSameLine__IR_OFF() throws Exception { doTest(); }
  public void testTerminatorOnOwnLineAfterCommentInCase() throws Exception { doTest(); }
  public void testSemicolonAfterCommaEnterFunSameLine() throws Exception { doEnterTest(); }
  public void testSemicolonAfterCommaEnterFunSameLine__IR_OFF() throws Exception { doEnterTest(); }
  public void testSemicolonAfterCommaEnterCaseSameLine() throws Exception { doEnterTest(); }
  public void testSemicolonAfterCommaEnterCaseSameLine__IR_OFF() throws Exception { doEnterTest(); }

  public void testSemicolonAfterCommaEnterIndent4() throws Exception {
    setIndentSize(4);
    doEnterTest();
  }

  public void testTrailingCommaBeforeDot() throws Exception { doTest(); }

  public void testCallArgumentsChopDownIfLong() throws Exception {
    getCommonSettings().RIGHT_MARGIN = 40;
    getCommonSettings().CALL_PARAMETERS_WRAP = CommonCodeStyleSettings.WRAP_ON_EVERY_ITEM;
    doTest();
  }

  public void testComprehensionsAligned() throws Exception { alignBlocks(); doTest(); }

  public void testDivContinuationIndent() throws Exception { doTest(); }
  public void testDivContinuationIndentEnter() throws Exception { doEnterTest(); }

  public void testFunctionClausesAlignedNewLineAfterArrow() throws Exception {
    getErlangSettings().ALIGN_FUNCTION_CLAUSES = true;
    getErlangSettings().NEW_LINE_AFTER_ARROW = ErlangCodeStyleSettings.NewLineAfterArrow.FORCE;
    doTest();
  }

  public void testNewLineAfterArrowNoSpaceAroundArrow() throws Exception {
    getErlangSettings().NEW_LINE_AFTER_ARROW = ErlangCodeStyleSettings.NewLineAfterArrow.FORCE_EXCEPT_ONE_LINE_CLAUSES;
    getErlangSettings().SPACE_AROUND_ARROW = false;
    doTest();
  }

  public void testCommaFirstFunctionParametersNotAligned() throws Exception {
    getErlangSettings().NEW_LINE_BEFORE_COMMA = true;
    getCommonSettings().METHOD_PARAMETERS_WRAP = CommonCodeStyleSettings.WRAP_ALWAYS;
    getCommonSettings().SPACE_AFTER_COMMA = false;
    doTest();
  }

  private void setUpFunctionParametersWrapIfLong() {
    CommonCodeStyleSettings settings = getCommonSettings();
    settings.RIGHT_MARGIN = 40;
    settings.METHOD_PARAMETERS_WRAP = CommonCodeStyleSettings.WRAP_AS_NEEDED;
  }

  private void setUpCommaFirst() {
    getErlangSettings().NEW_LINE_BEFORE_COMMA = true;
    alignBlocks();
  }

  private void alignBlocks() { getErlangSettings().ALIGN_MULTILINE_BLOCK = true; }

  private ErlangCodeStyleSettings getErlangSettings() {
    return myTemporarySettings.getCustomSettings(ErlangCodeStyleSettings.class);
  }

  private CommonCodeStyleSettings getCommonSettings() {
    return myTemporarySettings.getCommonSettings(ErlangLanguage.INSTANCE);
  }

  @Override
  protected String getTestDataPath() {
    return "testData/formatter/";
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    setTestStyleSettings();
    getErlangSettings().INDENT_RELATIVE = !getTestName(true).endsWith(INDENT_RELATIVE_OFF_SUFFIX);
  }

  @Override
  public void tearDown() throws Exception {
    restoreStyleSettings();
    super.tearDown();
  }

  private void setTestStyleSettings() {
    CodeStyleSettingsManager settingsManager = CodeStyleSettingsManager.getInstance(getProject());
    CodeStyleSettings currSettings = settingsManager.getCurrentSettings();
    assertNotNull(currSettings);
    myTemporarySettings = currSettings.clone();
    CodeStyleSettings.IndentOptions indentOptions = myTemporarySettings.getIndentOptions(ErlangFileType.MODULE);
    assertNotNull(indentOptions);
    settingsManager.setTemporarySettings(myTemporarySettings);
  }

  private void restoreStyleSettings() {
    CodeStyleSettingsManager.getInstance(getProject()).dropTemporarySettings();
  }
}