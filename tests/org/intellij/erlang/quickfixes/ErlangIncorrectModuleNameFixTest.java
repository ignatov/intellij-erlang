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

package org.intellij.erlang.quickfixes;

import com.intellij.codeInsight.daemon.impl.HighlightInfo;
import com.intellij.codeInsight.intention.IntentionAction;
import com.intellij.lang.annotation.HighlightSeverity;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.inspection.ErlangIncorrectModuleNameInspection;

import java.util.List;

public class ErlangIncorrectModuleNameFixTest extends ErlangQuickFixTestBase {
  @Override
  protected void setUp() throws Exception {
    super.setUp();
    //noinspection unchecked
    myFixture.enableInspections(ErlangIncorrectModuleNameInspection.class);
  }

  @Override
  protected String getTestDataPath() {
    return "testData/quickfixes/incorrect_module_name/";
  }

  public void testRenameModule() {
    doTest("Rename module");
    assertEmpty(getIncorrectModuleNameProblems());
  }

  public void testRenameModuleToQuotedUppercaseName() { doRenameModuleTest("Upper_case"); }
  public void testRenameModuleToQuotedNameWithDash() { doRenameModuleTest("my-mod"); }

  public void testRenameFile() { doRenameFileTest("abc.erl"); }
  public void testRenameFileQuoted() { doRenameFileTest("my-mod.erl"); }

  public void testRenameFileIsNotOfferedWhenTargetExists() {
    myFixture.addFileToProject("foo.erl", "-module(foo).\n");
    myFixture.configureByText("bar.erl", "-module(fo<caret>o).\n");
    assertNotEmpty(myFixture.filterAvailableIntentions("Rename module"));
    assertEmpty(myFixture.filterAvailableIntentions("Rename file"));
  }

  public void testFixFamilyNames() {
    myFixture.configureByFile("renameModule.erl");
    List<String> familyNames = ContainerUtil.map(myFixture.getAllQuickFixes(), IntentionAction::getFamilyName);
    assertContainsElements(familyNames, "Rename module", "Rename containing file");
  }

  public void testRenameModulePreview() {
    assertEquals("-module(renameModule).\n\nf() -> ok.", StringUtil.trim(doPreviewTest("Rename module")));
  }

  public void testRenameFilePreview() { doPreviewTest("Rename file"); }

  private String doPreviewTest(String fixName) {
    myFixture.configureByFile("renameModule.erl");
    String textBefore = myFixture.getEditor().getDocument().getText();
    IntentionAction action = ContainerUtil.getFirstItem(myFixture.filterAvailableIntentions(fixName));
    assertNotNull(action);
    String previewText = myFixture.getIntentionPreviewText(action);
    assertEquals("renameModule.erl", myFixture.getFile().getName());
    assertEquals(textBefore, myFixture.getEditor().getDocument().getText());
    return previewText;
  }

  public void testNoProblemWithoutModuleName() {
    myFixture.configureByText("abc.erl", "-module().\n\nf() -> ok.\n");
    List<HighlightInfo> infos = myFixture.doHighlighting(HighlightSeverity.WARNING);
    assertNotEmpty(ContainerUtil.filter(infos, info -> info.getDescription() != null));
    assertEmpty(getIncorrectModuleNameProblems(infos));
  }

  private void doRenameModuleTest(String fileName) {
    myFixture.configureByFile(fileName + ".erl");
    launchIntention("Rename module");
    assertEquals(fileName + ".erl", myFixture.getFile().getName());
    myFixture.checkResultByFile(fileName + "-after.erl");
    assertEmpty(getIncorrectModuleNameProblems());
  }

  private void doRenameFileTest(String expectedFileName) {
    String testName = getTestName(true);
    myFixture.configureByFile(testName + ".erl");
    launchIntention("Rename file");
    assertEquals(expectedFileName, myFixture.getFile().getName());
    myFixture.checkResultByFile(testName + "-after.erl");
    assertEmpty(getIncorrectModuleNameProblems());
  }

  private List<HighlightInfo> getIncorrectModuleNameProblems() {
    return getIncorrectModuleNameProblems(myFixture.doHighlighting(HighlightSeverity.WARNING));
  }

  private static List<HighlightInfo> getIncorrectModuleNameProblems(List<HighlightInfo> infos) {
    return ContainerUtil.filter(infos, info -> info.getDescription() != null && info.getDescription().startsWith("Module with name"));
  }
}
