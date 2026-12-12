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

package org.intellij.erlang.formatting;

import com.intellij.application.options.CodeStyle;
import com.intellij.psi.PsiFile;
import com.intellij.psi.codeStyle.CodeStyleSettings;
import com.intellij.psi.codeStyle.CodeStyleSettingsCustomizable;
import com.intellij.psi.codeStyle.CodeStyleSettingsCustomizableOptions;
import com.intellij.psi.codeStyle.CommonCodeStyleSettings;
import com.intellij.psi.codeStyle.CustomCodeStyleSettings;
import com.intellij.psi.codeStyle.LanguageCodeStyleSettingsProvider;
import com.intellij.psi.codeStyle.LanguageCodeStyleSettingsProvider.SettingsType;
import com.intellij.psi.util.PsiTreeUtil;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.ErlangLanguage;
import org.intellij.erlang.formatter.settings.ErlangCodeStyleSettings;
import org.intellij.erlang.formatter.settings.ErlangIndentOptionsEditor;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

public class ErlangIndentOptionsEditorTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  public void testGuardIndentDefault() {
    CodeStyleSettings settings = CodeStyle.createTestSettings();
    assertEquals(-1, guardIndent(settings));

    ErlangIndentOptionsEditor editor = createEditor(settings);
    assertFalse(editor.isModified(settings, indentOptions(settings)));
  }

  public void testGuardIndentRoundTrip() {
    CodeStyleSettings source = CodeStyle.createTestSettings();
    source.getCustomSettings(ErlangCodeStyleSettings.class).GUARD_INDENT_SIZE = 2;
    ErlangIndentOptionsEditor editor = createEditor(source);
    assertFalse(editor.isModified(source, indentOptions(source)));

    CodeStyleSettings target = CodeStyle.createTestSettings();
    assertTrue(editor.isModified(target, indentOptions(target)));
    editor.apply(target, indentOptions(target));
    assertEquals(2, guardIndent(target));
    assertFalse(editor.isModified(target, indentOptions(target)));

    editor.reset(CodeStyle.createTestSettings(), indentOptions(target));
    editor.apply(target, indentOptions(target));
    assertEquals(-1, guardIndent(target));
  }

  public void testDefaultIndentOptions() {
    CommonCodeStyleSettings.IndentOptions indentOptions = indentOptions(CodeStyle.createTestSettings());
    assertEquals(2, indentOptions.INDENT_SIZE);
    assertEquals(4, indentOptions.CONTINUATION_INDENT_SIZE);
    assertEquals(2, indentOptions.TAB_SIZE);
  }

  public void testSettingsPageUsesErlangEditor() {
    LanguageCodeStyleSettingsProvider provider = LanguageCodeStyleSettingsProvider.forLanguage(ErlangLanguage.INSTANCE);
    assertNotNull(provider);
    assertInstanceOf(provider.getIndentOptionsEditor(), ErlangIndentOptionsEditor.class);
  }

  public void testGuardIndentHintFollowsIndentField() {
    CodeStyleSettings settings = CodeStyle.createTestSettings();
    indentOptions(settings).INDENT_SIZE = 2;
    ErlangIndentOptionsEditor editor = createEditor(settings);
    assertEquals("2", editor.getGuardIndentField().getEmptyText().getText());

    editor.getIndentField().setText("6");
    assertEquals("6", editor.getGuardIndentField().getEmptyText().getText());

    editor.apply(settings, indentOptions(settings));
    assertEquals(6, indentOptions(settings).INDENT_SIZE);
    assertEquals(-1, guardIndent(settings));
  }

  private static ErlangIndentOptionsEditor createEditor(CodeStyleSettings settings) {
    ErlangIndentOptionsEditor editor = new ErlangIndentOptionsEditor();
    editor.createPanel();
    editor.reset(settings, indentOptions(settings));
    return editor;
  }

  private static CommonCodeStyleSettings.IndentOptions indentOptions(CodeStyleSettings settings) {
    CommonCodeStyleSettings.IndentOptions indentOptions = settings.getIndentOptions(ErlangFileType.MODULE);
    assertNotNull(indentOptions);
    return indentOptions;
  }

  private static int guardIndent(CodeStyleSettings settings) {
    return settings.getCustomSettings(ErlangCodeStyleSettings.class).GUARD_INDENT_SIZE;
  }

  public void testCodeSamples() {
    String spacing = provider().getCodeSample(SettingsType.SPACING_SETTINGS);
    assertTrue(spacing, spacing.startsWith("%% ping comment\nping(0, Pong_PID) ->"));
    assertTrue(spacing, spacing.endsWith("sort([]) -> []."));
    assertEquals(spacing, provider().getCodeSample(SettingsType.WRAPPING_AND_BRACES_SETTINGS));

    String indent = provider().getCodeSample(SettingsType.INDENT_SETTINGS);
    assertTrue(indent, indent.startsWith("foo() ->\n"));
    assertTrue(indent, indent.endsWith("bar(X)\n    when is_integer(X) ->\n    X."));

    String blankLines = provider().getCodeSample(SettingsType.BLANK_LINES_SETTINGS);
    assertEquals("hello(Name) ->\n    io:format(\"Hello, \" ++ Name).\n\nhello() -> hello(\"IntelliJ\").\n\n", blankLines);
    assertEquals(blankLines, provider().getCodeSample(SettingsType.COMMENTER_SETTINGS));
    assertEquals(blankLines, provider().getCodeSample(SettingsType.LANGUAGE_SPECIFIC));
  }

  public void testCodeSamplesParseWithoutErrors() {
    for (SettingsType type : SettingsType.values()) {
      String sample = provider().getCodeSample(type);
      PsiFile file = myFixture.configureByText("sample.erl", sample);
      assertFalse(type + ":\n" + sample, PsiTreeUtil.hasErrorElements(file));
    }
  }

  public void testSpacingSettings() {
    RecordingCustomizable consumer = customize(SettingsType.SPACING_SETTINGS);
    assertEquals(Arrays.asList("SPACE_AROUND_ASSIGNMENT_OPERATORS", "SPACE_AROUND_LOGICAL_OPERATORS",
                               "SPACE_AROUND_EQUALITY_OPERATORS", "SPACE_AROUND_ADDITIVE_OPERATORS",
                               "SPACE_AROUND_MULTIPLICATIVE_OPERATORS", "SPACE_AFTER_COMMA", "SPACE_BEFORE_COMMA"),
                 consumer.standardOptions);
    assertEquals("{SPACE_AROUND_ASSIGNMENT_OPERATORS=Assignment operator, " +
                 "SPACE_AROUND_LOGICAL_OPERATORS=Logical operators, " +
                 "SPACE_AROUND_EQUALITY_OPERATORS=Equality operators, " +
                 "SPACE_AROUND_ADDITIVE_OPERATORS=Additive operators, " +
                 "SPACE_AROUND_MULTIPLICATIVE_OPERATORS=Multiplicative operators}",
                 consumer.renamedOptions.toString());
    assertEquals(Arrays.asList("SPACE_AROUND_EQ_IN_RECORDS: = inside records [Around Operators]",
                               "SPACE_AROUND_SEND: Send operator [Around Operators]",
                               "SPACE_AROUND_ARROW: Right arrow [Around Operators]",
                               "SPACE_AROUND_LEFT_ARROW: Left arrow [Around Operators]",
                               "SPACE_AROUND_OR_IN_LISTS: | inside lists [Around Operators]"),
                 consumer.customOptions);
  }

  public void testBlankLinesSettings() {
    RecordingCustomizable consumer = customize(SettingsType.BLANK_LINES_SETTINGS);
    assertEquals(List.of("KEEP_BLANK_LINES_IN_CODE"), consumer.standardOptions);
    assertEmpty(consumer.renamedOptions.keySet());
    assertEmpty(consumer.customOptions);
  }

  public void testWrappingAndBracesSettings() {
    RecordingCustomizable consumer = customize(SettingsType.WRAPPING_AND_BRACES_SETTINGS);
    assertEquals(Arrays.asList("KEEP_FIRST_COLUMN_COMMENT", "CALL_PARAMETERS_WRAP", "METHOD_PARAMETERS_WRAP",
                               "BINARY_OPERATION_WRAP"),
                 consumer.standardOptions);
    assertEquals("{CALL_PARAMETERS_WRAP=Call arguments, METHOD_PARAMETERS_WRAP=Function parameters}",
                 consumer.renamedOptions.toString());
    assertEquals(Arrays.asList("EXPRESSION_IN_CLAUSE_WRAP: Expression in clause [null]",
                               "ALIGN_MULTILINE_BLOCK: Blocks (fun...end, etc) [Alignment]",
                               "ALIGN_FUNCTION_CLAUSES: Function clauses [Alignment]",
                               "ALIGN_FUN_CLAUSES: Fun expression clauses [Alignment]",
                               "ALIGN_GUARDS: Guards [Alignment]",
                               "ALIGN_RECORD_FIELD_ASSIGNMENTS: Record field assignments [Alignment]",
                               "INDENT_RELATIVE: Honor relative [null]",
                               "NEW_LINE_BEFORE_COMMA: Comma first style [null]",
                               "NEW_LINE_AFTER_ARROW: Newline after '->' [null]",
                               "UNIFORM_BINARY_EXPRESSIONS: Uniform binary expressions style [null]"),
                 consumer.customOptions);

    Object[] wrapOptions = consumer.customOptionValues.get("EXPRESSION_IN_CLAUSE_WRAP");
    assertEquals(2, wrapOptions.length);
    assertOrderedEquals((String[])wrapOptions[0], CodeStyleSettingsCustomizableOptions.getInstance().WRAP_OPTIONS);
    assertTrue(Arrays.equals(CodeStyleSettingsCustomizable.WRAP_VALUES, (int[])wrapOptions[1]));

    Object[] arrowOptions = consumer.customOptionValues.get("NEW_LINE_AFTER_ARROW");
    assertEquals(2, arrowOptions.length);
    assertOrderedEquals((String[])arrowOptions[0], "Do not force", "Force", "Force, except one-line clauses");
    assertTrue(Arrays.equals(ErlangCodeStyleSettings.NewLineAfterArrow.VALUES, (int[])arrowOptions[1]));

    assertEquals(0, consumer.customOptionValues.get("ALIGN_GUARDS").length);
  }

  public void testOtherSettingsTypesShowNothing() {
    for (SettingsType type : Arrays.asList(SettingsType.INDENT_SETTINGS, SettingsType.COMMENTER_SETTINGS,
                                           SettingsType.LANGUAGE_SPECIFIC)) {
      RecordingCustomizable consumer = customize(type);
      assertEmpty(type.toString(), consumer.standardOptions);
      assertEmpty(type.toString(), consumer.renamedOptions.keySet());
      assertEmpty(type.toString(), consumer.customOptions);
    }
  }

  private static LanguageCodeStyleSettingsProvider provider() {
    LanguageCodeStyleSettingsProvider provider = LanguageCodeStyleSettingsProvider.forLanguage(ErlangLanguage.INSTANCE);
    assertNotNull(provider);
    return provider;
  }

  private static RecordingCustomizable customize(SettingsType type) {
    RecordingCustomizable consumer = new RecordingCustomizable();
    provider().customizeSettings(consumer, type);
    return consumer;
  }

  private static class RecordingCustomizable implements CodeStyleSettingsCustomizable {
    final List<String> standardOptions = new ArrayList<>();
    final Map<String, String> renamedOptions = new LinkedHashMap<>();
    final List<String> customOptions = new ArrayList<>();
    final Map<String, Object[]> customOptionValues = new LinkedHashMap<>();

    @Override
    public void showAllStandardOptions() {
      fail("showAllStandardOptions must not be called");
    }

    @Override
    public void showStandardOptions(String... optionNames) {
      standardOptions.addAll(Arrays.asList(optionNames));
    }

    @Override
    public void renameStandardOption(@NotNull String fieldName, @NotNull String newTitle) {
      renamedOptions.put(fieldName, newTitle);
    }

    @Override
    public void showCustomOption(@NotNull Class<? extends CustomCodeStyleSettings> settingsClass,
                                 @NotNull String fieldName,
                                 @NotNull String title,
                                 String groupName,
                                 Object... options) {
      assertEquals(ErlangCodeStyleSettings.class, settingsClass);
      customOptions.add(fieldName + ": " + title + " [" + groupName + "]");
      customOptionValues.put(fieldName, options);
    }
  }
}
