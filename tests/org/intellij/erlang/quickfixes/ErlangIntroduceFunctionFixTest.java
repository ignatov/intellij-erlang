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

package org.intellij.erlang.quickfixes;

import com.intellij.codeInsight.daemon.impl.HighlightInfo;
import com.intellij.codeInspection.InspectionManager;
import com.intellij.codeInspection.LocalInspectionTool;
import com.intellij.codeInspection.ProblemDescriptor;
import com.intellij.codeInspection.QuickFix;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.progress.EmptyProgressIndicator;
import com.intellij.openapi.progress.ProgressManager;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.inspection.ErlangUnresolvedExportFunctionInspection;
import org.intellij.erlang.inspection.ErlangUnresolvedFunctionInspection;

import java.util.List;

public class ErlangIntroduceFunctionFixTest extends ErlangQuickFixTestBase {
  @SuppressWarnings("unchecked")
  @Override
  protected void setUp() throws Exception {
    super.setUp();
    myFixture.enableInspections(ErlangUnresolvedFunctionInspection.class);
    myFixture.enableInspections(ErlangUnresolvedExportFunctionInspection.class);
  }

  @Override
  protected String getTestDataPath() {
    return "testData/quickfixes/introduce_function/";
  }

  public void testFunctionCall()        { doTest("Create Function lll/6"); }
  public void testFunctionExpression()  { doTest("Create Function lll/6"); }
  public void testFunctionSpec()        { doTest("Create Function lll/6"); }
  public void testFunctionExport()      { doTest("Create Function lll/6"); }
  public void testQuote()               { doTest("Create Function 'q ote'/0"); }
  public void testQuotedExport()        { doTest("Create Function 'q ote'/0"); }
  public void testQuotedSpec()          { doTest("Create Function 'q ote'/0"); }
  public void testQuotedFunExpression() { doTest("Create Function 'q ote'/0"); }
  public void testReservedWordExport()  { doTest("Create Function 'case'/0"); }
  public void testReservedWordCall()    { doTest("Create Function 'case'/0"); }
  public void testReservedWordSpec()    { doTest("Create Function 'end'/0"); }
  public void testReservedWordFunExpression() { doTest("Create Function 'maybe'/0"); }

  public void testNoCreateFunctionForFunOfOtherModule() {
    myFixture.addFileToProject("b.erl", "-module(b).\n");
    myFixture.configureByText("a.erl", """
      -module(a).
      -export([f/0]).
      f() -> fun b:no_<caret>such/1.
      """);
    assertNotNull(ContainerUtil.find(myFixture.doHighlighting(),
                                     (HighlightInfo info) -> "Unresolved function no_such/1".equals(info.getDescription())));
    assertEmpty(myFixture.filterAvailableIntentions("Create Function"));
  }

  public void testApplyFixWithoutEditorExport() {
    doApplyFixWithoutEditorTest(new ErlangUnresolvedExportFunctionInspection(), "lll(_Arg0, _Arg1, _Arg2, _Arg3, _Arg4, _Arg5) ->");
  }

  public void testApplyFixWithoutEditorCall() {
    doApplyFixWithoutEditorTest(new ErlangUnresolvedFunctionInspection(), "lll(N, Aaaa, Ooo, Tuple, List, Init2) ->");
  }

  public void testApplyFixWithoutEditorTwoCalls() {
    myFixture.configureByFile(getTestName(true) + ".erl");
    List<ProblemDescriptor> problems = ProgressManager.getInstance().runProcess(
      () -> new ErlangUnresolvedFunctionInspection().processFile(myFixture.getFile(), InspectionManager.getInstance(getProject())),
      new EmptyProgressIndicator());
    assertSize(2, problems);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      for (ProblemDescriptor descriptor : problems) {
        @SuppressWarnings("unchecked")
        QuickFix<ProblemDescriptor> fix = (QuickFix<ProblemDescriptor>) descriptor.getFixes()[0];
        fix.applyFix(getProject(), descriptor);
      }
    });
    String text = myFixture.getFile().getText();
    assertEquals(text, 1, StringUtil.getOccurrenceCount(text, "h() ->"));
  }

  private void doApplyFixWithoutEditorTest(LocalInspectionTool inspection, String expectedHeader) {
    String testName = getTestName(true);
    myFixture.configureByFile(testName + ".erl");
    List<ProblemDescriptor> problems = ProgressManager.getInstance().runProcess(
      () -> inspection.processFile(myFixture.getFile(), InspectionManager.getInstance(getProject())),
      new EmptyProgressIndicator());
    assertSize(1, problems);
    ProblemDescriptor descriptor = problems.get(0);
    QuickFix<?>[] fixes = descriptor.getFixes();
    assertNotNull(fixes);
    assertSize(1, fixes);
    @SuppressWarnings("unchecked")
    QuickFix<ProblemDescriptor> fix = (QuickFix<ProblemDescriptor>) fixes[0];
    assertInstanceOf(fix, ErlangCreateFunctionQuickFix.class);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> fix.applyFix(getProject(), descriptor));
    assertTrue(myFixture.getFile().getText(),
               myFixture.getFile().getText().contains(expectedHeader + "\n  " + ErlangCreateFunctionQuickFix.FUNCTION_BODY_DEFAULT_TEXT));
    assertEquals("Create Function lll/6", fix.getName());
  }
}
