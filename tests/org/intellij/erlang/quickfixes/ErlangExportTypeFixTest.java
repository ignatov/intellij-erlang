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

import com.intellij.codeInsight.daemon.impl.analysis.FileHighlightingSetting;
import com.intellij.codeInsight.daemon.impl.analysis.HighlightingSettingsPerFile;
import com.intellij.ide.PowerSaveMode;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.inspection.ErlangUnusedTypeInspection;
import org.intellij.erlang.intention.ErlangExportTypeIntention;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangTypeDefinition;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;

public class ErlangExportTypeFixTest extends ErlangQuickFixTestBase {
  @Override
  protected void setUp() throws Exception {
    super.setUp();
    //noinspection unchecked
    myFixture.enableInspections(ErlangUnusedTypeInspection.class);
  }

  @Override
  protected String getTestDataPath() {
    return "testData/quickfixes/export_type/";
  }

  public void testEmpty()    { doTest("Export type"); }
  public void testWithout()  { doTest("Export type"); }
  public void testCommon()   { doTest("Export type"); }
  public void testDelete()   { doTest("Remove type"); }
  public void testQuotedAtom()       { doTest("Export type"); }
  public void testQuotedAtomCommon() { doTest("Export type"); }
  public void testQuotedAtomWithBracketsCommon() { doTest("Export type"); }
  public void testMacroNamed()       { doTest("Export type"); }
  public void testMacroNamedExportAbove() { doTest("Export type"); }
  public void testMacroNamedExportBelow() { doTest("Export type"); }
  public void testFirstTypeHasComment()  { doTest("Export type"); }

  public void testMacroNamedByIntention() {
    myFixture.configureByFile("macroNamed.erl");
    ErlangExportTypeIntention intention = new ErlangExportTypeIntention();
    WriteCommandAction.runWriteCommandAction(getProject(), () -> intention.invoke(getProject(), myFixture.getEditor(), myFixture.getFile()));
    myFixture.checkResultByFile("macroNamed-after.erl");
  }

  public void testNotOfferedForMacroDefinedAfterFunction() {
    myFixture.configureByFile("macroDefinedAfterFunction.erl");
    assertEmpty(myFixture.filterAvailableIntentions("Export type"));
    assertSize(1, myFixture.filterAvailableIntentions("Remove type"));
    assertFalse(new ErlangExportTypeIntention().isAvailable(getProject(), myFixture.getEditor(), myFixture.getFile()));
    String before = myFixture.getFile().getText();
    ErlangTypeDefinition type = ((ErlangFile) myFixture.getFile()).getTypes().getFirst();
    WriteCommandAction.runWriteCommandAction(getProject(), () -> ErlangExportTypeFix.processType(getProject(), type));
    assertEquals(before, myFixture.getFile().getText());
  }

  public void testExportOfferedOnce() {
    myFixture.configureByFile("exportOfferedOnce.erl");
    var actions = myFixture.filterAvailableIntentions("Export type");
    assertEquals("one \"Export type\" action on an unused type: " + actions, 1, actions.size());
  }

  public void testExportOfferedOnceWhenInspectionDisabled() {
    myFixture.disableInspections(new ErlangUnusedTypeInspection());
    myFixture.configureByFile("exportOfferedOnce.erl");
    assertExportOfferedOnce();
  }

  public void testExportOfferedOnceOnUsedType() {
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\n-type foo<caret>() :: atom().\n-spec f() -> foo().\nf() -> ok.\n");
    assertExportOfferedOnce();
  }

  public void testExportOfferedOnceOnTypeUsedOnlyInIncludedHeader() {
    myFixture.addFileToProject("h.hrl", "-record(r, {a :: foo()}).\n");
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\n-type foo<caret>() :: atom().\n-include(\"h.hrl\").\nf() -> #r{a = x}.\n");
    assertExportOfferedOnce();
  }

  public void testExportOfferedOnceWithCaretOnTypeKeyword() {
    myFixture.configureByText("a.erl", "-module(a).\n-ty<caret>pe foo() :: atom().\n");
    assertExportOfferedOnce();
  }

  public void testExportOfferedOnceWhenInspectionsSkipped()  { assertExportOfferedOnceWithHighlighting(FileHighlightingSetting.SKIP_INSPECTION); }
  public void testExportOfferedOnceWhenHighlightingSkipped() { assertExportOfferedOnceWithHighlighting(FileHighlightingSetting.SKIP_HIGHLIGHTING); }
  public void testExportOfferedOnceWhenEssentialOnly()       { assertExportOfferedOnceWithHighlighting(FileHighlightingSetting.ESSENTIAL); }

  // The light fixture runs the inspections even in Power Save Mode, so only the availability of the intention is checked
  public void testExportIntentionAvailableInPowerSaveMode() {
    myFixture.configureByFile("exportOfferedOnce.erl");
    PowerSaveMode.setEnabled(true);
    try {
      assertTrue(new ErlangExportTypeIntention().isAvailable(getProject(), myFixture.getEditor(), myFixture.getFile()));
    }
    finally {
      PowerSaveMode.setEnabled(false);
    }
  }

  private void assertExportOfferedOnceWithHighlighting(FileHighlightingSetting setting) {
    myFixture.configureByFile("exportOfferedOnce.erl");
    HighlightingSettingsPerFile settings = HighlightingSettingsPerFile.getInstance(getProject());
    settings.setHighlightingSettingForRoot(myFixture.getFile(), setting);
    try {
      assertExportOfferedOnce();
    }
    finally {
      settings.setHighlightingSettingForRoot(myFixture.getFile(), FileHighlightingSetting.FORCE_HIGHLIGHTING);
    }
  }

  private void assertExportOfferedOnce() {
    var actions = myFixture.filterAvailableIntentions("Export type");
    assertEquals(String.valueOf(actions), 1, actions.size());
    myFixture.launchAction(actions.getFirst());
    assertEquals(myFixture.getFile().getText(), 1, ErlangPsiImplUtil.getExportedTypeSignatures((ErlangFile) myFixture.getFile()).size());
  }

  public void testIntentionNotOfferedForExportedType() {
    myFixture.configureByFile("exportedType.erl");
    assertFalse(new ErlangExportTypeIntention().isAvailable(getProject(), myFixture.getEditor(), myFixture.getFile()));
    assertEmpty(myFixture.filterAvailableIntentions("Export type"));
  }

  public void testIntentionOfferedForTypeExportedWithOtherArity() {
    myFixture.configureByText("a.erl", "-export_type([t/1, u/0]).\n-type t<caret>() :: atom().\n-type t(A) :: A.\n-type u() :: t().");
    assertTrue(new ErlangExportTypeIntention().isAvailable(getProject(), myFixture.getEditor(), myFixture.getFile()));
  }

  public void testIntentionNotOfferedForTypeInSecondExportTypeAttribute() {
    myFixture.configureByText("a.erl", "-export_type([u/0]).\n-export_type([t/0]).\n-type t<caret>() :: atom().\n-type u() :: atom().");
    assertFalse(new ErlangExportTypeIntention().isAvailable(getProject(), myFixture.getEditor(), myFixture.getFile()));
  }

  public void testIntentionNotOfferedForExportedQuotedType() {
    myFixture.configureByText("a.erl", "-export_type(['my-type'/0]).\n-type 'my-<caret>type'() :: atom().");
    assertFalse(new ErlangExportTypeIntention().isAvailable(getProject(), myFixture.getEditor(), myFixture.getFile()));
  }

  public void testIntentionNotOfferedForTypeExportedWithEscapedAtom() {
    myFixture.configureByText("a.erl", "-export_type(['\\x74'/0]).\n-type t<caret>() :: atom().");
    assertFalse(new ErlangExportTypeIntention().isAvailable(getProject(), myFixture.getEditor(), myFixture.getFile()));
  }

  public void testIntentionNotOfferedForEscapedTypeNameExportedPlain() {
    myFixture.configureByText("a.erl", "-export_type([t/0]).\n-type '\\x74<caret>'() :: atom().");
    assertFalse(new ErlangExportTypeIntention().isAvailable(getProject(), myFixture.getEditor(), myFixture.getFile()));
  }

  public void testIntentionOfferedForTypeExportedWithOtherEscapedAtom() {
    myFixture.configureByText("a.erl", "-export_type(['\\x75'/0]).\n-type t<caret>() :: atom().\n-type u() :: t().");
    assertTrue(new ErlangExportTypeIntention().isAvailable(getProject(), myFixture.getEditor(), myFixture.getFile()));
  }

  public void testNoUnusedTypeForTypeExportedWithEscapedAtom() {
    doTestNoUnusedTypeAndNoExportAction("-export_type(['\\x74'/0]).\n-type t<caret>() :: atom().");
  }

  public void testNoUnusedTypeForEscapedTypeNameExportedPlain() {
    doTestNoUnusedTypeAndNoExportAction("-export_type([t/0]).\n-type '\\x74<caret>'() :: atom().");
  }

  private void doTestNoUnusedTypeAndNoExportAction(String text) {
    myFixture.configureByText("a.erl", text);
    assertEmpty(ContainerUtil.filter(myFixture.doHighlighting(), h -> h.getDescription() != null && h.getDescription().startsWith("Unused type")));
    assertEmpty(myFixture.filterAvailableIntentions("Export type"));
  }
}
