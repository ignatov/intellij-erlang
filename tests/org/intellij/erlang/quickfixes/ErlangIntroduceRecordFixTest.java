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
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.documentation.ErlangDocumentationProvider;
import org.intellij.erlang.inspection.ErlangUnresolvedRecordInspection;
import org.intellij.erlang.psi.ErlangFile;

public class ErlangIntroduceRecordFixTest extends ErlangQuickFixTestBase {

  @SuppressWarnings("unchecked")
  @Override
  protected void setUp() throws Exception {
    super.setUp();
    myFixture.enableInspections(ErlangUnresolvedRecordInspection.class);
  }

  @Override
  protected String getTestDataPath() {
    return "testData/quickfixes/introduce_record/";
  }

  private void doIntroduceRecordTest()       { doTest("Introduce new record"); }

  public void testSimple()                   { doIntroduceRecordTest(); }
  public void testWithPrecedingFunctions()   { doIntroduceRecordTest(); }
  public void testWithPrecedingRecords()     { doIntroduceRecordTest(); }
  public void testSurroundedByDeclarations() { doIntroduceRecordTest(); }
  public void testWithFields()               { doIntroduceRecordTest(); }
  public void testAloneMacro()               { doIntroduceRecordTest(); }
  public void testReservedWordName()         { doIntroduceRecordTest(); }
  public void testVariableName()             { doIntroduceRecordTest(); }
  public void testUsedInSpecOfFirstFunction() { doIntroduceRecordTest(); }
  public void testUsedInBodyOfFunctionWithSpec() { doIntroduceRecordTest(); }
  public void testUsedInCallback()           { doIntroduceRecordTest(); }
  public void testSpecInConditionalBlock()   { doIntroduceRecordTest(); }
  public void testFirstFunctionHasComment()  { doIntroduceRecordTest(); }
  public void testCommentRightBelowModule()  { doIntroduceRecordTest(); }
  public void testCommentSeparatedByEmptyLine() { doIntroduceRecordTest(); }
  public void testTrailingCommentAboveFirstFunction() { doIntroduceRecordTest(); }

  public void testFirstFunctionKeepsDocComment() {
    doTest("Introduce new record", "firstFunctionHasComment");
    var function = ((ErlangFile) myFixture.getFile()).getFunctions().getFirst();
    String doc = new ErlangDocumentationProvider().generateDoc(function, null);
    assertTrue(doc, doc.contains("Starts it."));
  }

  // a record of the current file cannot resolve #nosuch:rec, and -record(nosuch:rec, {a}). is not valid Erlang (#2082)
  public void testQualifiedRecord() {
    myFixture.configureByFile(getTestName(true) + ".erl");
    assertEmpty(myFixture.filterAvailableIntentions("Introduce new record"));
  }

  public void testQualifiedRecordInSpec() {
    myFixture.configureByText("a.erl", """
      -module(a).
      -export([f/0]).
      -spec f() -> #nosuch:re<caret>c{}.
      f() -> ok.
      """);
    assertNotNull(ContainerUtil.find(myFixture.doHighlighting(),
                                     (HighlightInfo info) -> "Unresolved record 'nosuch:rec'".equals(info.getDescription())));
    assertEmpty(myFixture.filterAvailableIntentions("Introduce new record"));
  }
}
