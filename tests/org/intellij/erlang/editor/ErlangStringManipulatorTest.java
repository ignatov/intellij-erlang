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
import com.intellij.psi.LiteralTextEscaper;
import com.intellij.psi.PsiDocumentManager;
import com.intellij.psi.PsiFile;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import com.intellij.util.IncorrectOperationException;
import org.intellij.erlang.psi.ErlangExpression;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.ErlangStringLiteral;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.List;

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

  public void testContentChangeWithTrailingBackslash() {
    changeContent("f() -> \"a<caret>bc\".", "abc\\");
    assertBodyIsOneValidStringLiteral();
  }

  public void testContentChangeWithQuoteKeepsAllText() {
    changeContent("f() -> \"a<caret>bc\".", "say \"hi\"");
    String text = myFixture.getEditor().getDocument().getText();
    assertTrue(text, text.contains("hi"));
    assertBodyIsOneValidStringLiteral();
  }

  public void testContentChangeWithTwoQuotedParts() {
    changeContent("f() -> \"a<caret>bc\".", "a\" \"b");
    assertBodyIsOneValidStringLiteral();
  }

  public void testContentChangeEscapesBackslashAndQuote() {
    changeContent("f() -> \"a<caret>bc\".", "\\d+ \"x\"\n");
    assertEquals("f() -> \"\\\\d+ \\\"x\\\"\\n\".", myFixture.getEditor().getDocument().getText());
  }

  public void testVerbatimSigilContentChangeKeepsBackslash() {
    changeContent("f() -> ~B\"a<caret>bc\".", "\\d+");
    assertEquals("f() -> ~B\"\\d+\".", myFixture.getEditor().getDocument().getText());
  }

  public void testTripleQuotedContentChangeKeepsBackslashAndQuote() {
    changeContent("f() -> \"\"\"\n  a<caret>bc\n  \"\"\".", "  \\d \"x\"");
    assertEquals("f() -> \"\"\"\n  \\d \"x\"\n  \"\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testPlainStringEscapesDecoded() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"a<caret>\\\\d\\\"\\x41\\x{42}\\101\\^A\\n\".");
    TextRange range = ElementManipulators.getValueTextRange(literal);
    LiteralTextEscaper<ErlangStringLiteral> escaper = literal.createLiteralTextEscaper();
    StringBuilder decoded = new StringBuilder();
    assertTrue(escaper.decode(range, decoded));
    assertEquals("a\\d\"ABA\u0001\n", decoded.toString());
    int[] expectedOffsets = {0, 1, 3, 4, 6, 10, 16, 20, 23, 25};
    for (int i = 0; i < expectedOffsets.length; i++) {
      assertEquals(String.valueOf(i), range.getStartOffset() + expectedOffsets[i], escaper.getOffsetInHost(i, range));
    }
  }

  public void testControlEscapesDecoded() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"a<caret>\\^?\\^a\\b\\e\\f\\r\\s\\t\\v\\d\".");
    StringBuilder decoded = new StringBuilder();
    assertTrue(literal.createLiteralTextEscaper().decode(ElementManipulators.getValueTextRange(literal), decoded));
    assertEquals("a\u007f\u0001\b\u001b\f\r \t\u000b\u007f", decoded.toString());
  }

  public void testContentChangeKeepsDeleteControlEscapeValue() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"a<caret>\\^?\".");
    String value = decodedValue(literal);
    changeContent(literal, value + "x");
    assertEquals("f() -> \"a\\^?x\".", myFixture.getEditor().getDocument().getText());
    assertEquals("a\u007fx", decodedValue(PsiTreeUtil.findChildOfType(myFixture.getFile(), ErlangStringLiteral.class)));
  }

  public void testContentChangeKeepsRawLineBreaksAndTabs() {
    changeContent("f() -> \"SELECT *\n  FROM\tt<caret>\".", "SELECT *\n  FROM\tt\nWHERE\tx\"");
    assertEquals("f() -> \"SELECT *\n  FROM\tt\nWHERE\tx\\\"\".", myFixture.getEditor().getDocument().getText());
  }

  public void testContentChangeKeepsEscapedLineBreaksAndTabs() {
    changeContent("f() -> \"a\\n<caret>b\\t\".", "a\nb\tc");
    assertEquals("f() -> \"a\\nb\\tc\".", myFixture.getEditor().getDocument().getText());
  }

  public void testContentChangeKeepsEscapedCarriageReturnInMultiLineString() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"GET / HTTP/1.1\\r\\n\nHost: x\\r\\n<caret>\".");
    changeContent(literal, decodedValue(literal) + "x");
    assertEquals("f() -> \"GET / HTTP/1.1\\r\\n\nHost: x\\r\\nx\".", myFixture.getEditor().getDocument().getText());
  }

  public void testContentChangeKeepsMixedLineBreaksAndTabs() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"a\\nb\nc\\td\te<caret>\".");
    changeContent(literal, decodedValue(literal) + "x");
    assertEquals("f() -> \"a\\nb\nc\\td\tex\".", myFixture.getEditor().getDocument().getText());
  }

  public void testContentChangeAfterOctalEscapeKeepsValue() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"a\\1<caret>\".");
    changeContent(literal, decodedValue(literal) + "2");
    assertEquals("a\u00012", decodedValue(PsiTreeUtil.findChildOfType(myFixture.getFile(), ErlangStringLiteral.class)));
  }

  public void testMalformedEscapeNotDecoded() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"a<caret>\\x4g\".");
    StringBuilder decoded = new StringBuilder();
    assertFalse(literal.createLiteralTextEscaper().decode(ElementManipulators.getValueTextRange(literal), decoded));
    assertEquals("a", decoded.toString());
  }

  public void testContentChangeRoundTrip() {
    String content = "a\\b\"c\td\u0001e\u007f\b\u001b\f\r\n\u000b";
    changeContent("f() -> \"a<caret>bc\".", content);
    ErlangStringLiteral literal = PsiTreeUtil.findChildOfType(myFixture.getFile(), ErlangStringLiteral.class);
    StringBuilder decoded = new StringBuilder();
    assertTrue(literal.createLiteralTextEscaper().decode(ElementManipulators.getValueTextRange(literal), decoded));
    assertEquals(content, decoded.toString());
  }

  public void testUpdateTextRefusesNonLiteral() {
    ErlangStringLiteral literal = literalAtCaret("f() -> \"a<caret>bc\".");
    for (String text : new String[]{"\"abc\\\"", "\"a\" \"b\"", "\"say \"hi\"\""}) {
      assertThrows(IncorrectOperationException.class, () ->
        WriteCommandAction.runWriteCommandAction(getProject(), () -> {
          literal.updateText(text);
        }));
    }
    assertEquals("f() -> \"abc\".", myFixture.getEditor().getDocument().getText());
  }

  private void changeContent(String text, String newContent) {
    changeContent(literalAtCaret(text), newContent);
  }

  private static String decodedValue(ErlangStringLiteral literal) {
    StringBuilder decoded = new StringBuilder();
    assertTrue(literal.createLiteralTextEscaper().decode(ElementManipulators.getValueTextRange(literal), decoded));
    return decoded.toString();
  }

  private void changeContent(ErlangStringLiteral literal, String newContent) {
    WriteCommandAction.runWriteCommandAction(getProject(), () -> {
      ElementManipulators.handleContentChange(literal, newContent);
    });
    PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
  }

  private void assertBodyIsOneValidStringLiteral() {
    PsiFile file = myFixture.getFile();
    String text = file.getText();
    assertFalse(text, PsiTreeUtil.hasErrorElements(file));
    ErlangFunction function = ((ErlangFile)file).getFunctions().getFirst();
    List<ErlangExpression> body = function.getFirstClause().getClauseBody().getExpressionList();
    assertEquals(text, 1, body.size());
    assertInstanceOf(body.getFirst(), ErlangStringLiteral.class);
  }

  private ErlangStringLiteral literalAtCaret(String text) {
    myFixture.configureByText("a.erl", text);
    return getElementAtCaret(ErlangStringLiteral.class);
  }
}
