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

import com.intellij.application.options.CodeStyle;
import com.intellij.openapi.actionSystem.IdeActions;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.psi.codeStyle.CodeStyleSettings;
import com.intellij.psi.codeStyle.CodeStyleSettingsManager;
import com.intellij.psi.codeStyle.CommonCodeStyleSettings;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.io.File;

public class ErlangAutoIndentTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final boolean OVERRIDE_TEST_DATA = false;

  @Override
  protected String getTestDataPath() {
    return "testData/auto-indent/";
  }

  private void doTest() throws Exception {
    String testName = getTestName(true);
    myFixture.configureByFile(testName + ".erl");
    myFixture.type("\n");

    String after = String.format("%s-after.erl", testName);
    if (OVERRIDE_TEST_DATA) {
      FileUtil.writeToFile(new File(myFixture.getTestDataPath() + "/" + after), myFixture.getFile().getText());
    }
    myFixture.checkResultByFile(after);
  }

  public void testFunctionClause()              throws Exception { doTest(); }
  public void testAfterExpression()             throws Exception { doTest(); }
  public void testAfterIf()                     throws Exception { doTest(); }
  public void testAfterIf2()                    throws Exception { doTest(); }
  public void test337()                         throws Exception { doTest(); }
  public void testIfBeforeIf()                  throws Exception { doTest(); }
  public void testNoReformatAfterInsertedText() throws Exception { doTest(); }
  public void testAfterExpressionBeforeDot()       throws Exception { doTest(); }
  public void testAfterExpressionBeforeSemicolon() throws Exception { doTest(); }
  public void testAfterExpressionBeforeEndInCase() throws Exception { doTest(); }
  public void testAfterExpressionBeforeEndInReceive() throws Exception { doTest(); }
  public void testAfterExpressionBeforeEndInReceiveAfter() throws Exception { doTest(); }
  public void testAfterExpressionBeforeEndInIf() throws Exception { doTest(); }
  public void testAfterExpressionBeforeEndInFun() throws Exception { doTest(); }
  public void testAfterExpressionBeforeEndInFunClauseOnNewLine() throws Exception { doTest(); }
  public void testAfterExpressionBeforeEndInTryCatch() throws Exception { doTest(); }
  public void testAfterExpressionBeforeEndInBegin() throws Exception { doTest(); }
  public void testAfterExpressionBeforeEndInNestedCase() throws Exception { doTest(); }
  public void testAfterCommentBeforeEndInCase() throws Exception { doTest(); }
  public void testAfterLastExpressionBeforeEndInCase() throws Exception { doTest(); }
  public void testAfterExpressionBeforeSemicolonInCase() throws Exception { doTest(); }
  public void testAfterExpressionBeforeSemicolonInNestedCase() throws Exception { doTest(); }
  public void testAfterExpressionBeforeSemicolonInReceive() throws Exception { doTest(); }
  public void testAfterExpressionBeforeSemicolonInIf() throws Exception { doTest(); }
  public void testAfterExpressionBeforeSemicolonInFun() throws Exception { doTest(); }
  public void testAfterExpressionBeforeSemicolonInCatch() throws Exception { doTest(); }
  public void testAfterCaseClauseSemicolon() throws Exception { doTest(); }
  public void testAfterCommentBeforeSemicolonInCase() throws Exception { doTest(); }
  public void testAfterExpressionInCaseBeforeDot()  throws Exception { doTest(); }
  public void testAfterExpressionInBeginBeforeDot() throws Exception { doTest(); }
  public void testAfterExpressionInTryBeforeDot()   throws Exception { doTest(); }
  public void testAfterExpressionInNestedBlocksBeforeDot() throws Exception { doTest(); }
  public void testAfterExpressionInReceiveBeforeDot() throws Exception { doTest(); }
  public void testAfterExpressionInIndentedFunctionBeforeDot() throws Exception { doTest(); }
  public void testAfterExpressionInCaseInIndentedFunctionBeforeDot() throws Exception { doTest(); }
  public void testAutoIndentLinesWithExpressionBeforeDot()       throws Exception { doAutoIndentLinesTest(true); }
  public void testAutoIndentLinesWithExpressionInCaseBeforeDot() throws Exception { doAutoIndentLinesTest(true); }
  public void testAutoIndentLinesOfDotAfterExpressionInCase()    throws Exception { doAutoIndentLinesTest(false); }

  private void doAutoIndentLinesTest(boolean selectAll) {
    String testName = getTestName(true);
    myFixture.configureByFile(testName + ".erl");
    if (selectAll) {
      myFixture.getEditor().getSelectionModel().setSelection(0, myFixture.getEditor().getDocument().getTextLength());
    }
    myFixture.performEditorAction(IdeActions.ACTION_EDITOR_AUTO_INDENT_LINES);
    myFixture.checkResultByFile(testName + "-after.erl");
  }

  public void testAfterExpressionIndentedWithTabsInCaseBeforeDot() throws Exception { doTestWithTabs(); }

  public void testAfterFragmentMacroCallInCaseIndentedWithTabs() throws Exception { doTestWithTabs(); }

  private void doTestWithTabs() throws Exception {
    CodeStyleSettings settings = CodeStyle.getSettings(getProject()).clone();
    CommonCodeStyleSettings.IndentOptions indentOptions = settings.getIndentOptions(ErlangFileType.MODULE);
    indentOptions.USE_TAB_CHARACTER = true;
    indentOptions.TAB_SIZE = 4;
    indentOptions.INDENT_SIZE = 4;
    CodeStyleSettingsManager settingsManager = CodeStyleSettingsManager.getInstance(getProject());
    settingsManager.setTemporarySettings(settings);
    try {
      doTest();
    }
    finally {
      settingsManager.dropTemporarySettings();
    }
  }

  public void testAfterFragmentMacroCall()      throws Exception { doTest(); }
  public void testAfterFunctionClauseSemicolon() throws Exception { doTest(); }
  public void testAfterFunctionEnd()            throws Exception { doTest(); }
  public void testAfterCallAfterFragmentMacroCall() throws Exception { doTest(); }
  public void testAfterFragmentMacroCallBeforeDot() throws Exception { doTest(); }
  public void testAfterFragmentMacroCallWithIndent4BeforeDot() throws Exception { doTest(); }
  public void testAfterFragmentMacroCallWithIndent4BeforeDotAtEndOfFile() throws Exception { doTest(); }
  public void testAfterExpressionAfterFragmentMacroCall() throws Exception { doTest(); }
  public void testAfterExpressionAfterFragmentMacroCallBeforeExpression() throws Exception { doTest(); }
  public void testAfterStrayExpressionAfterFunctionEnd() throws Exception { doTest(); }
  public void testAfterTupleMatchAfterFragmentMacroCall() throws Exception { doTest(); }
  public void testAfterCallAfterFragmentMacroCallAtEndOfFile() throws Exception { doTest(); }
  public void testAfterExpressionAfterFragmentMacroCallBeforeFunction() throws Exception { doTest(); }
  public void testAfterStrayDotAfterFragmentMacroCall() throws Exception { doTest(); }
  public void testAfterFragmentMacroCallInCase() throws Exception { doTest(); }
  public void testAfterFragmentMacroCallInFun()  throws Exception { doTest(); }
  public void testAfterCaseEndBeforeExpression() throws Exception { doTest(); }
  public void testAfterFragmentMacroCallBeforeEndInCase() throws Exception { doTest(); }
  public void testAfterFragmentMacroCallBeforeEndInFun()  throws Exception { doTest(); }
  public void testAfterFragmentMacroCallInCaseAtEndOfFile() throws Exception { doTest(); }
  public void testAfterSecondCallOnLineOfFragmentMacroCall() throws Exception { doTest(); }
  public void testAfterThirdCallOnLineOfFragmentMacroCall() throws Exception { doTest(); }
  public void testAfterSecondCallOnLineOfFragmentMacroCallWithIndent4() throws Exception { doTest(); }
  public void testAfterSecondCallOnLineOfFunctionHeadAndFragmentMacroCall() throws Exception { doTest(); }
  public void testAfterFragmentMacroCallWithComment() throws Exception { doTest(); }
  public void testAfterFragmentMacroCallWithDocComment() throws Exception { doTest(); }
  public void testAfterFragmentMacroCallWithCommentOnOwnLine() throws Exception { doTest(); }
  public void testAfterCallAfterFragmentMacroCallWithComment() throws Exception { doTest(); }
  public void testAfterCommentAfterFunctionEnd() throws Exception { doTest(); }
}