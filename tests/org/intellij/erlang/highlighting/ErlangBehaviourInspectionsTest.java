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

import com.intellij.codeInsight.intention.IntentionAction;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.editor.Document;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.psi.PsiDocumentManager;
import com.intellij.psi.PsiFile;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.inspection.ErlangDuplicateBehaviourInspection;
import org.intellij.erlang.inspection.ErlangUndefinedBehaviourInspection;
import org.intellij.erlang.inspection.ErlangUndefinedCallbackFunctionInspection;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

public class ErlangBehaviourInspectionsTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected void setUp() throws Exception {
    super.setUp();
    //noinspection unchecked
    myFixture.enableInspections(ErlangUndefinedCallbackFunctionInspection.class,
                                ErlangDuplicateBehaviourInspection.class,
                                ErlangUndefinedBehaviourInspection.class);
  }

  @Override
  protected String getTestDataPath() {
    return "testData/highlighting/behaviour/";
  }

  public void testHighlighting()                  { doHighlightingTest("testUndefined.erl", "b1.erl"); }
  public void testHighlightingSeveralBehaviours() { doHighlightingTest("testTwoUndefined.erl", "b1.erl", "b2.erl"); }
  public void testHighlightingDuplicate()         { doHighlightingTest("testDuplicate.erl", "b1.erl"); }
  public void testHighlightingUndefined()         { doHighlightingTest("testUndefinedBehaviour.erl", "b1.erl", "b_info.erl", "m1.erl"); }

  public void testTwoConflicting()    { doHighlightingTest("testTwoConflicting.erl", "b1.erl", "b3.erl"); }
  public void testThreeConflicting()  { doHighlightingTest("testThreeConflicting.erl", "b1.erl", "b2.erl", "b3.erl"); }

  public void testCallbackImplementationsAreExported()     { doCallbacksFixTest("testImplemented.erl", "b1.erl"); }
  public void testCallbackImplementationsAreExportedOnce() { doCallbacksFixTest("testExported.erl", "b1.erl"); }
  public void testTest()                                   { doCallbacksFixTest("testBoth.erl", "b1.erl"); }

  public void testParenthesizedCallbacks()                 { doHighlightingTest("testParens.erl", "bParens.erl"); }
  public void testParenthesizedCallbacksUndefined()        { doHighlightingTest("testParensUndefined.erl", "bParens.erl"); }
  public void testParenthesizedOptionalCallback()          { doHighlightingTest("testParensOptional.erl", "bParens.erl"); }
  public void testParenthesizedCallbackIsExported()        { doCallbacksFixTest("testImplementedParens.erl", "bParens.erl"); }
  public void testParenthesizedCallbackIsCreated()         { doCallbacksFixTest("testCreatedParens.erl", "bParens.erl"); }
  public void testTupleOptionalCallbacks()                 { doHighlightingTest("testTupleOptional.erl", "bTuple.erl"); }
  public void testOptionalCallbacksWithDigitSeparators()  { doHighlightingTest("testSeparatorsOptional.erl", "bSeparators.erl"); }
  public void testQuotedCallbackImplemented()             { doHighlightingTest("testQuotedImplemented.erl", "bQuoted.erl"); }
  public void testQuotedCallbackIsCreated()               { doCallbacksFixTest("testCreatedQuoted.erl", "bQuoted.erl"); }
  public void testQuotedCallbackIsExported()              { doCallbacksFixTest("testExportedQuoted.erl", "bQuoted.erl"); }

  public void testRemoveDuplicate() {
    myFixture.configureByFiles("testRemoveDuplicate.erl", "b1.erl", "b2.erl");
    launchIntention(ErlangDuplicateBehaviourInspection.FIX_MESSAGE);
    myFixture.checkResultByFile("testRemoveDuplicate-after.erl");
  }

  public void testCallbacksFixAfterBehaviourIsDeleted() {
    PsiFile behaviourFile = myFixture.addFileToProject("b.erl", "-module(b).\n-callback init(term()) -> ok.\n");
    myFixture.configureByText("m.erl", "-module(m).\n-behaviour(<caret>b).\n");
    IntentionAction action = ContainerUtil.getFirstItem(
      myFixture.filterAvailableIntentions(ErlangUndefinedCallbackFunctionInspection.FIX_MESSAGE));
    assertNotNull(action);

    WriteCommandAction.runWriteCommandAction(getProject(), behaviourFile::delete);

    myFixture.launchAction(action);
    myFixture.checkResult("-module(m).\n-behaviour(b).\n");
  }

  public void testCallbacksFixAfterCallbackIsRemoved() {
    PsiFile behaviourFile = myFixture.addFileToProject("b.erl", "-module(b).\n-callback init(term()) -> ok.\n");
    myFixture.configureByText("m.erl", "-module(m).\n-behaviour(<caret>b).\n");
    IntentionAction action = ContainerUtil.getFirstItem(
      myFixture.filterAvailableIntentions(ErlangUndefinedCallbackFunctionInspection.FIX_MESSAGE));
    assertNotNull(action);

    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      PsiDocumentManager documentManager = PsiDocumentManager.getInstance(getProject());
      Document document = documentManager.getDocument(behaviourFile);
      assertNotNull(document);
      document.setText("-module(b).\n");
      documentManager.commitDocument(document);
    });

    myFixture.launchAction(action);
    myFixture.checkResult("-module(m).\n-behaviour(b).\n");
  }


  private void doHighlightingTest(String... files) {
    myFixture.configureByFiles(files);
    myFixture.checkHighlighting(true, false, false);
  }

  private void doCallbacksFixTest(String... files) {
    myFixture.configureByFiles(files);
    launchIntention(ErlangUndefinedCallbackFunctionInspection.FIX_MESSAGE);
    String expectedResultFile = FileUtil.getNameWithoutExtension(files[0]) + "-after.erl";
    myFixture.checkResultByFile(expectedResultFile);
  }
}
