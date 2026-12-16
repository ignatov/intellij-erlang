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
import org.intellij.erlang.ErlangStringLiteralEscaper;
import org.intellij.erlang.psi.ErlangStringLiteral;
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
      ElementManipulators.handleContentChange(literal, "xyz");
    });
    assertEquals("f() -> ~\"\"\"\n  xyz\n  \"\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testTripleQuotedEscaperStripsClosingLineIndentation() {
    ErlangStringLiteral literal = literalAtCaret("f() ->\n  \"\"\"\n  he<caret>llo\n    world\n  \"\"\".");
    ErlangStringLiteralEscaper escaper = literal.createLiteralTextEscaper();
    TextRange range = ElementManipulators.getValueTextRange(literal);
    StringBuilder decoded = new StringBuilder();
    assertTrue(escaper.decode(range, decoded));
    assertEquals("hello\n  world", decoded.toString());
    String hostText = literal.getText();
    assertEquals(hostText.indexOf("hello"), escaper.getOffsetInHost(0, range));
    assertEquals(hostText.indexOf("world"), escaper.getOffsetInHost("hello\n  ".length(), range));
  }

  public void testTripleQuotedEscaperEveryOffsetMapping() {
    ErlangStringLiteral literal = literalAtCaret("f() ->\n  \"\"\"\n  ab<caret>\n\n    cd\n  \"\"\".");
    ErlangStringLiteralEscaper escaper = literal.createLiteralTextEscaper();
    TextRange range = ElementManipulators.getValueTextRange(literal);
    StringBuilder decoded = new StringBuilder();
    assertTrue(escaper.decode(range, decoded));
    assertEquals("ab\n\n  cd", decoded.toString());
    String hostText = literal.getText();
    for (int i = 0; i < decoded.length(); i++) {
      int hostOffset = escaper.getOffsetInHost(i, range);
      assertEquals("mismatch at decoded offset " + i, decoded.charAt(i), hostText.charAt(hostOffset));
    }
    assertEquals(range.getEndOffset(), escaper.getOffsetInHost(decoded.length(), range));
    assertEquals(hostText.indexOf("ab"), escaper.getOffsetInHost(-1, range));
    assertEquals(range.getEndOffset(), escaper.getOffsetInHost(decoded.length() + 5, range));

    // Also verify getOffsetInHost works without a prior decode call
    ErlangStringLiteralEscaper freshEscaper = literal.createLiteralTextEscaper();
    assertEquals(hostText.indexOf("cd"), freshEscaper.getOffsetInHost("ab\n\n  ".length(), range));
  }

  public void testTripleQuotedEscaperSigilsAndMoreThanThreeQuotes() {
    for (String prefix : new String[]{"~", "~b", "~B", "~s", "~S"}) {
      ErlangStringLiteral literal = literalAtCaret("f() ->\n  " + prefix + "\"\"\"\n  he<caret>llo\n    world\n  \"\"\".");
      ErlangStringLiteralEscaper escaper = literal.createLiteralTextEscaper();
      TextRange range = ElementManipulators.getValueTextRange(literal);
      StringBuilder decoded = new StringBuilder();
      assertTrue(prefix, escaper.decode(range, decoded));
      assertEquals(prefix, "hello\n  world", decoded.toString());
    }

    ErlangStringLiteral fourQuotes = literalAtCaret("f() ->\n  \"\"\"\"\n  a \"\"\" <caret>b\n    c\n  \"\"\"\".");
    ErlangStringLiteralEscaper escaper = fourQuotes.createLiteralTextEscaper();
    TextRange range = ElementManipulators.getValueTextRange(fourQuotes);
    StringBuilder decoded = new StringBuilder();
    assertTrue(escaper.decode(range, decoded));
    assertEquals("a \"\"\" b\n  c", decoded.toString());
  }

  public void testTripleQuotedEscaperTabsAndWhitespaceOnlyLines() {
    ErlangStringLiteral literal = literalAtCaret("f() ->\n\t\"\"\"\n\ta<caret>\n\t  \n\t\tb\n\t\"\"\".");
    ErlangStringLiteralEscaper escaper = literal.createLiteralTextEscaper();
    TextRange range = ElementManipulators.getValueTextRange(literal);
    StringBuilder decoded = new StringBuilder();
    assertTrue(escaper.decode(range, decoded));
    assertEquals("a\n  \n\tb", decoded.toString());
    String hostText = literal.getText();
    assertEquals(hostText.indexOf("a"), escaper.getOffsetInHost(0, range));
    assertEquals(hostText.indexOf("\tb"), escaper.getOffsetInHost("a\n  \n".length(), range));
  }

  public void testTripleQuotedEscaperEmptyAndSubRange() {
    ErlangStringLiteral empty = literalAtCaret("f() -> \"\"\"\n  <caret>\"\"\".");
    ErlangStringLiteralEscaper emptyEscaper = empty.createLiteralTextEscaper();
    TextRange emptyRange = ElementManipulators.getValueTextRange(empty);
    StringBuilder emptyDecoded = new StringBuilder();
    assertTrue(emptyEscaper.decode(emptyRange, emptyDecoded));
    assertEquals("", emptyDecoded.toString());
    assertEquals(emptyRange.getStartOffset(), emptyEscaper.getOffsetInHost(0, emptyRange));

    ErlangStringLiteral literal = literalAtCaret("f() ->\n  \"\"\"\n  he<caret>llo\n    world\n  \"\"\".");
    ErlangStringLiteralEscaper escaper = literal.createLiteralTextEscaper();
    String hostText = literal.getText();
    int subStart = hostText.indexOf("llo");
    int subEnd = hostText.indexOf("rld");
    TextRange subRange = TextRange.create(subStart, subEnd);
    StringBuilder subDecoded = new StringBuilder();
    assertTrue(escaper.decode(subRange, subDecoded));
    assertEquals("llo\n  wo", subDecoded.toString());
    assertEquals(subStart, escaper.getOffsetInHost(0, subRange));
    assertEquals(hostText.indexOf("wo"), escaper.getOffsetInHost("llo\n  ".length(), subRange));
    assertEquals(subEnd, escaper.getOffsetInHost(subDecoded.length(), subRange));
  }

  public void testTripleQuotedEscaperUnderIndentedAndIncomplete() {
    ErlangStringLiteral underIndented = literalAtCaret("f() ->\n  \"\"\"\n  he<caret>llo\n world\n  \"\"\".");
    ErlangStringLiteralEscaper escaper = underIndented.createLiteralTextEscaper();
    TextRange range = ElementManipulators.getValueTextRange(underIndented);
    StringBuilder decoded = new StringBuilder();
    assertTrue(escaper.decode(range, decoded));
    assertEquals("hello\n world", decoded.toString());
    assertEquals(underIndented.getText().indexOf(" world"), escaper.getOffsetInHost("hello\n".length(), range));

    assertEquals("", ErlangStringManipulator.getTripleQuotedIndent("\"\"\"\n  hello"));
    assertEquals("", ErlangStringManipulator.getTripleQuotedIndent("\"\"\"\n  hello\"\"\""));
    assertEquals("  ", ErlangStringManipulator.getTripleQuotedIndent("\"\"\"\r\n  a\r\n  \"\"\""));
  }

  public void testTripleQuotedMultilineAndEmptyContentChange() {
    ErlangStringLiteral literal = literalAtCaret("f() ->\n  \"\"\"\n  a<caret>bc\n  \"\"\".");
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(literal, "hello\n\n  world");
    });
    assertEquals("f() ->\n  \"\"\"\n  hello\n\n    world\n  \"\"\".", myFixture.getEditor().getDocument().getText());

    // Round-trip: decoding the updated literal yields the exact same content
    ErlangStringLiteral updated = literalAtCaret("f() ->\n  \"\"\"\n  he<caret>llo\n\n    world\n  \"\"\".");
    ErlangStringLiteralEscaper escaper = updated.createLiteralTextEscaper();
    StringBuilder decoded = new StringBuilder();
    assertTrue(escaper.decode(ElementManipulators.getValueTextRange(updated), decoded));
    assertEquals("hello\n\n  world", decoded.toString());

    // Empty triple-quoted string content change inserts a closing line break
    ErlangStringLiteral empty = literalAtCaret("f() ->\n  \"\"\"\n  <caret>\"\"\".");
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(empty, "xyz");
    });
    assertEquals("f() ->\n  \"\"\"\n  xyz\n  \"\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testTripleQuotedSubRangeContentChange() {
    ErlangStringLiteral literal = literalAtCaret("f() ->\n  \"\"\"\n  he<caret>llo\n  world\n  \"\"\".");
    String hostText = literal.getText();
    int lloStart = hostText.indexOf("llo");
    TextRange subRange = TextRange.create(lloStart, lloStart + 3);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(literal, subRange, "y\nthere");
    });
    assertEquals("f() ->\n  \"\"\"\n  hey\n  there\n  world\n  \"\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testTripleQuotedSubRangeContentChangePreservesNextLineIndent() {
    ErlangStringLiteral literal = literalAtCaret("f() ->\n  \"\"\"\n  <caret>x\n  world\n  \"\"\".");
    String hostText = literal.getText();
    int xStart = hostText.indexOf("x");
    TextRange subRange = TextRange.create(xStart, xStart + 2);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(literal, subRange, "z\n");
    });
    assertEquals("f() ->\n  \"\"\"\n  z\n  world\n  \"\"\".", myFixture.getEditor().getDocument().getText());

    ErlangStringLiteral splitLine = literalAtCaret("f() ->\n  \"\"\"\n  he<caret>llo\n  \"\"\".");
    String splitHost = splitLine.getText();
    int heStart = splitHost.indexOf("he");
    TextRange heRange = TextRange.create(heStart, heStart + 2);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(splitLine, heRange, "a\n");
    });
    assertEquals("f() ->\n  \"\"\"\n  a\n  llo\n  \"\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testTripleQuotedEscaperSubRangeIntersectingIndentPrefix() {
    ErlangStringLiteral literal = literalAtCaret("f() ->\n  \"\"\"\n  <caret>x\n  world\n  \"\"\".");
    ErlangStringLiteralEscaper escaper = literal.createLiteralTextEscaper();

    // Range [5, 7) starts inside line 1's 2-space indentation prefix [4, 6)
    TextRange startsInIndent = TextRange.create(5, 7);
    StringBuilder decodedStart = new StringBuilder();
    assertTrue(escaper.decode(startsInIndent, decodedStart));
    assertEquals("x", decodedStart.toString());
    assertEquals(6, escaper.getOffsetInHost(0, startsInIndent));
    assertEquals(7, escaper.getOffsetInHost(1, startsInIndent));

    // Range [6, 9) ends inside line 2's 2-space indentation prefix [8, 10)
    TextRange endsInIndent = TextRange.create(6, 9);
    StringBuilder decodedEnd = new StringBuilder();
    assertTrue(escaper.decode(endsInIndent, decodedEnd));
    assertEquals("x\n", decodedEnd.toString());
    assertEquals(6, escaper.getOffsetInHost(0, endsInIndent));
    assertEquals(7, escaper.getOffsetInHost(1, endsInIndent));
    assertEquals(9, escaper.getOffsetInHost(2, endsInIndent));

    // Range [4, 5) lies entirely inside line 1's indentation prefix [4, 6)
    TextRange withinIndent = TextRange.create(4, 5);
    StringBuilder decodedWithin = new StringBuilder();
    assertTrue(escaper.decode(withinIndent, decodedWithin));
    assertEquals("", decodedWithin.toString());
    assertEquals(5, escaper.getOffsetInHost(0, withinIndent));
  }

  public void testTripleQuotedSubRangeRoundTripIntersectingIndentPrefix() {
    String source = "f() ->\n  \"\"\"\n  <caret>x\n  world\n  \"\"\".";
    String expected = source.replace("<caret>", "");
    for (TextRange range : new TextRange[]{
      TextRange.create(5, 7),
      TextRange.create(6, 9),
      TextRange.create(4, 5),
      TextRange.create(5, 6),
      TextRange.create(4, 6),
      TextRange.create(5, 9)
    }) {
      ErlangStringLiteral literal = literalAtCaret(source);
      ErlangStringLiteralEscaper escaper = literal.createLiteralTextEscaper();
      StringBuilder decoded = new StringBuilder();
      assertTrue(range.toString(), escaper.decode(range, decoded));
      WriteCommandAction.runWriteCommandAction(getProject(), () -> {
        ElementManipulators.handleContentChange(literal, range, decoded.toString());
      });
      assertEquals("round-trip failed for " + range, expected, myFixture.getEditor().getDocument().getText());
    }

    // Non-identity edits on ranges intersecting indentation prefixes
    ErlangStringLiteral startInIndent = literalAtCaret(source);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(startInIndent, TextRange.create(5, 7), "z");
    });
    assertEquals("f() ->\n  \"\"\"\n  z\n  world\n  \"\"\".", myFixture.getEditor().getDocument().getText());

    ErlangStringLiteral endInIndent = literalAtCaret(source);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(endInIndent, TextRange.create(6, 9), "z\n");
    });
    assertEquals("f() ->\n  \"\"\"\n  z\n  world\n  \"\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testPlainStringAndSigilEscaperUnaffected() {
    ErlangStringLiteral plain = literalAtCaret("f() -> \"  a<caret>bc\".");
    ErlangStringLiteralEscaper plainEscaper = plain.createLiteralTextEscaper();
    TextRange plainRange = ElementManipulators.getValueTextRange(plain);
    StringBuilder plainDecoded = new StringBuilder();
    assertTrue(plainEscaper.decode(plainRange, plainDecoded));
    assertEquals("  abc", plainDecoded.toString());
    assertEquals(plainRange.getStartOffset(), plainEscaper.getOffsetInHost(0, plainRange));

    ErlangStringLiteral sigil = literalAtCaret("f() -> ~\"  a<caret>bc\".");
    ErlangStringLiteralEscaper sigilEscaper = sigil.createLiteralTextEscaper();
    TextRange sigilRange = ElementManipulators.getValueTextRange(sigil);
    StringBuilder sigilDecoded = new StringBuilder();
    assertTrue(sigilEscaper.decode(sigilRange, sigilDecoded));
    assertEquals("  abc", sigilDecoded.toString());
    assertEquals(sigilRange.getStartOffset(), sigilEscaper.getOffsetInHost(0, sigilRange));
  }

  private ErlangStringLiteral literalAtCaret(String text) {
    myFixture.configureByText("a.erl", text);
    return getElementAtCaret(ErlangStringLiteral.class);
  }
}
