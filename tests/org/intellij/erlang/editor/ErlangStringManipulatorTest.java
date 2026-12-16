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

package org.intellij.erlang.editor;

import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.util.TextRange;
import com.intellij.psi.ElementManipulators;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import org.intellij.erlang.psi.ErlangStringLiteral;
import org.intellij.erlang.psi.impl.ErlangElementFactory;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

public class ErlangStringManipulatorTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return new DefaultLightProjectDescriptor() {
      @Override
      public Sdk getSdk() {
        return ErlangSdkType.createMockSdk("testData/mockSdk-R27/", ErlangSdkRelease.V_27_0);
      }
    };
  }

  public void testSigilContentRange() {
    assertEquals("abc", ElementManipulators.getValueText(literalAtCaret("f() -> ~\"a<caret>bc\".")));
  }

  public void testTripleQuotedContentRange() {
    String value = ElementManipulators.getValueText(literalAtCaret("f() -> \"\"\"\n  {\"a\": <caret>1}\n  \"\"\"."));
    assertFalse(value, value.startsWith("\""));
    assertFalse(value, value.endsWith("\""));
  }

  public void testSigilContentChange() {
    ErlangStringLiteral literal = literalAtCaret("f() -> ~\"a<caret>bc\".");
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(literal, "xyz");
    });
    assertEquals("f() -> ~\"xyz\".", myFixture.getEditor().getDocument().getText());
  }

  public void testPlainStringContentRange() {
    assertEquals("abc", ElementManipulators.getValueText(literalAtCaret("f() -> \"a<caret>bc\".")));
  }

  public void testEmptyPlainStringContentRange() {
    assertEquals("", ElementManipulators.getValueText(literalAtCaret("f() -> <caret>\"\".")));
  }

  public void testSigilDelimitersContentRange() {
    String[][] delimiters = {{"\"", "\""}, {"'", "'"}, {"(", ")"}, {"[", "]"}, {"{", "}"}, {"<", ">"},
      {"/", "/"}, {"|", "|"}, {"`", "`"}, {"#", "#"}};
    for (String prefix : new String[]{"~", "~b", "~B", "~s", "~S"}) {
      for (String[] delimiter : delimiters) {
        String sigil = prefix + delimiter[0] + "abc" + delimiter[1];
        assertEquals(sigil, "abc", ElementManipulators.getValueText(literalAtCaret("f() -> <caret>" + sigil + ".")));
      }
    }
  }

  public void testEmptySigilContentRange() {
    assertEquals("", ElementManipulators.getValueText(literalAtCaret("f() -> <caret>~\"\".")));
  }

  public void testTripleQuotedValueText() {
    assertEquals("  {\"a\": 1}", ElementManipulators.getValueText(literalAtCaret("f() -> \"\"\"\n  {\"a\": <caret>1}\n  \"\"\".")));
  }

  public void testMoreThanThreeQuotesValueText() {
    assertEquals("  a \"\"\" b", ElementManipulators.getValueText(literalAtCaret("f() -> \"\"\"\"\n  a \"\"\" <caret>b\n  \"\"\"\".")));
  }

  public void testTripleQuotedSigilValueText() {
    assertEquals("x\ny", ElementManipulators.getValueText(literalAtCaret("f() -> ~b\"\"\"\"\n<caret>x\ny\n\"\"\"\".")));
  }

  public void testEmptyTripleQuotedValueText() {
    assertEquals("", ElementManipulators.getValueText(literalAtCaret("f() -> \"\"\"\n  <caret>\"\"\".")));
  }

  public void testTripleQuotedContentChange() {
    ErlangStringLiteral literal = literalAtCaret("f() -> ~\"\"\"\n  a<caret>bc\n  \"\"\".");
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(literal, "  xyz");
    });
    assertEquals("f() -> ~\"\"\"\n  xyz\n  \"\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testEmptyTripleQuotedContentChange() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"\"\"\n  <caret>\"\"\".");
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(literal, "  xyz");
    });
    assertEquals("f() -> \"\"\"\n  xyz\n  \"\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testEmptyTripleQuotedUnindentedContentChange() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"\"\"\n  <caret>\"\"\".");
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(literal, "abc");
    });
    assertEquals("f() -> \"\"\"\n  abc\n  \"\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testEmptyTripleQuotedMultilineUnindentedContentChange() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"\"\"\n  <caret>\"\"\".");
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(literal, "abc\n\ndef");
    });
    assertEquals("f() -> \"\"\"\n  abc\n\n  def\n  \"\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testEmptyTripleQuotedMultilineCrlfUnindentedContentChange() {
    ErlangStringLiteral literal = (ErlangStringLiteral)ErlangElementFactory.createExpressionFromText(getProject(), "\"\"\"\r\n  \"\"\"");
    ErlangStringLiteral updated = WriteCommandAction.writeCommandAction(getProject()).compute(
      () -> ElementManipulators.handleContentChange(literal, "abc\r\n\r\ndef")
    );
    assertNotNull(updated);
    assertEquals("\"\"\"\r\n  abc\r\n\r\n  def\r\n  \"\"\"", updated.getText());
  }

  public void testEmptyTripleQuotedTabIndentedContentChange() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"\"\"\n\t<caret>\"\"\".");
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(literal, "abc");
    });
    assertEquals("f() -> \"\"\"\n\tabc\n\t\"\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testEmptyTripleQuotedContentChangeWithEmptyText() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"\"\"\n  <caret>\"\"\".");
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(literal, "");
    });
    assertEquals("f() -> \"\"\"\n  \"\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testEmptyUnindentedTripleQuotedContentChange() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"\"\"\n<caret>\"\"\".");
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(literal, "xyz");
    });
    assertEquals("f() -> \"\"\"\nxyz\n\"\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testEmptyTripleQuotedSigilAndFourQuotesContentChange() {
    for (String[] pair : new String[][]{
      {"f() -> ~\"\"\"\n  <caret>\"\"\".", "f() -> ~\"\"\"\n  xyz\n  \"\"\"."},
      {"f() -> ~b\"\"\"\n  <caret>\"\"\".", "f() -> ~b\"\"\"\n  xyz\n  \"\"\"."},
      {"f() -> \"\"\"\"\n  <caret>\"\"\"\".", "f() -> \"\"\"\"\n  xyz\n  \"\"\"\"."}
    }) {
      ErlangStringLiteral literal = literalAtCaret(pair[0]);
      WriteCommandAction.runWriteCommandAction(getProject(), () -> {
        ElementManipulators.handleContentChange(literal, "  xyz");
      });
      assertEquals(pair[1], myFixture.getEditor().getDocument().getText());
    }
  }

  public void testEmptyTripleQuotedWithTrailingSpacesOnOpeningLineContentChange() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"\"\"  \n  <caret>\"\"\".");
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(literal, "  xyz");
    });
    assertEquals("f() -> \"\"\"  \n  xyz\n  \"\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testSingleEmptyLineTripleQuotedContentChange() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"\"\"\n\n  <caret>\"\"\".");
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(literal, "  xyz");
    });
    assertEquals("f() -> \"\"\"\n  xyz\n  \"\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testEmptyPlainAndSigilStringContentChange() {
    for (String[] pair : new String[][]{
      {"f() -> <caret>\"\".", "f() -> \"xyz\"."},
      {"f() -> <caret>~\"\".", "f() -> ~\"xyz\"."}
    }) {
      ErlangStringLiteral literal = literalAtCaret(pair[0]);
      WriteCommandAction.runWriteCommandAction(getProject(), () -> {
        ElementManipulators.handleContentChange(literal, "xyz");
      });
      assertEquals(pair[1], myFixture.getEditor().getDocument().getText());
    }
  }

  public void testPartialEmptyRangeInsertInNonEmptyTripleQuoted() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"\"\"\n  a<caret>bc\n  \"\"\".");
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(literal, TextRange.create(4, 4), "  ");
    });
    assertEquals("f() -> \"\"\"\n    abc\n  \"\"\".", myFixture.getEditor().getDocument().getText());
  }

  private ErlangStringLiteral literalAtCaret(String text) {
    myFixture.configureByText("a.erl", text);
    return getElementAtCaret(ErlangStringLiteral.class);
  }
}
