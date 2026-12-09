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

package org.intellij.erlang.typing;

import com.intellij.codeInsight.CodeInsightSettings;
import com.intellij.codeInsight.editorActions.TypedHandlerDelegate.Result;
import com.intellij.psi.PsiFile;
import org.intellij.erlang.editor.ErlangTypedHandler;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

public class ErlangTypedHandlerTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  public void testNotPaired() { doTest('(', "foo() -> <caret>a", "foo() -> (<caret>a"); }
  public void testPaired()    { doTest('(', "foo<caret>", "foo(<caret>)"); }
  public void testBeforeDot() { doTest('{', "foo() -> #rec<caret>.", "foo() -> #rec{<caret>}."); }
  public void testBeforeRpar(){ doTest('{', "foo(#rec<caret>) -> ok.", "foo(#rec{<caret>}) -> ok."); }

  public void testBinaryAtEndOfFile()        { doTest('<', "foo() -> <<caret>", "foo() -> <<<caret>>>"); }
  public void testBinaryBeforeDot()          { doTest('<', "foo() -> <<caret>.", "foo() -> <<<caret>>>."); }
  public void testBinaryBeforeComma()        { doTest('<', "foo() -> {<<caret>, a}.", "foo() -> {<<<caret>>>, a}."); }
  public void testBinaryBeforeAtom()         { doTest('<', "foo() -> <<caret>a.", "foo() -> <<<caret>a."); }
  public void testBinaryAlreadyClosed()      { doTest('<', "foo() -> <<caret> >>.", "foo() -> <<<caret> >>."); }
  public void testLessThanIsNotPaired()      { doTest('<', "foo(X) -> X <caret>", "foo(X) -> X <<caret>"); }
  public void testLessThanAtStartOfFile()    { doTest('<', "<caret>", "<<caret>"); }
  public void testClosingQuoteOfStringIsTypedOver()            { doTest('"', "foo() -> \"a<caret>\".", "foo() -> \"a\"<caret>."); }
  public void testClosingQuoteOfSigilStringIsTypedOver()       { doTest('"', "foo() -> ~\"a<caret>\".", "foo() -> ~\"a\"<caret>."); }
  public void testClosingQuoteOfSingleQuoteSigilIsTypedOver()  { doTest('\'', "foo() -> ~'a<caret>'.", "foo() -> ~'a'<caret>."); }
  public void testClosingQuoteOfPrefixedSigilIsTypedOver()      { doTest('"', "foo() -> ~s\"a<caret>\".", "foo() -> ~s\"a\"<caret>."); }
  public void testClosingQuoteOfVerbatimSigilIsTypedOver()      { doTest('\'', "foo() -> ~B'a\\<caret>'.", "foo() -> ~B'a\\'<caret>."); }
  public void testClosingQuoteOfEmptySigilIsTypedOver()         { doTest('"', "foo() -> ~b\"<caret>\".", "foo() -> ~b\"\"<caret>."); }
  public void testClosingQuotesOfTripleQuotedSigilAreTypedOver() {
    doTest('"', "foo() -> ~\"\"\"\n  a\n  \"\"<caret>\".", "foo() -> ~\"\"\"\n  a\n  \"\"\"<caret>.");
  }
  public void testQuoteInsideSigilIsNotPaired()                 { doTest('"', "foo() -> ~\"a<caret>b\".", "foo() -> ~\"a\"<caret>b\"."); }
  public void testEscapedQuoteInSigilIsTyped()                  { doTest('"', "foo() -> ~\"a\\<caret>\".", "foo() -> ~\"a\\\"<caret>\"."); }
  public void testClosingQuoteAfterEscapedBackslashIsTypedOver() { doTest('"', "foo() -> ~\"a\\\\<caret>\".", "foo() -> ~\"a\\\\\"<caret>."); }
  public void testQuoteBeforeClosingParenOfSigilIsTyped()       { doTest('"', "foo() -> ~s(a<caret>).", "foo() -> ~s(a\"<caret>)."); }
  public void testBinaryInTextFileNotPaired() {
    myFixture.configureByText("a.txt", "<caret>");
    myFixture.type("<<");
    myFixture.checkResult("<<<caret>");
  }

  public void testBinaryNotPairedWhenAutoInsertDisabled() {
    CodeInsightSettings settings = CodeInsightSettings.getInstance();
    boolean old = settings.AUTOINSERT_PAIR_BRACKET;
    settings.AUTOINSERT_PAIR_BRACKET = false;
    try {
      doTest('<', "foo() -> <<caret>.", "foo() -> <<<caret>.");
    }
    finally {
      settings.AUTOINSERT_PAIR_BRACKET = old;
    }
  }

  public void testAutoPopupOnColon() {
    PsiFile file = myFixture.configureByText("a.erl", "foo() -> lists<caret>");
    assertEquals(Result.STOP, new ErlangTypedHandler().checkAutoPopup(':', getProject(), myFixture.getEditor(), file));
  }

  public void testNoAutoPopupOnOtherChar() {
    PsiFile file = myFixture.configureByText("a.erl", "foo() -> lists<caret>");
    assertEquals(Result.CONTINUE, new ErlangTypedHandler().checkAutoPopup('(', getProject(), myFixture.getEditor(), file));
  }

  public void testNoAutoPopupOnColonInTextFile() {
    PsiFile file = myFixture.configureByText("a.txt", "lists<caret>");
    assertEquals(Result.CONTINUE, new ErlangTypedHandler().checkAutoPopup(':', getProject(), myFixture.getEditor(), file));
  }

  public void testCharTypedInTextFile() {
    PsiFile file = myFixture.configureByText("a.txt", "<<caret>");
    assertEquals(Result.CONTINUE, new ErlangTypedHandler().charTyped('<', getProject(), myFixture.getEditor(), file));
    myFixture.checkResult("<<caret>");
  }

  private void doTest(char c, String before, String after) {
    myFixture.configureByText("a.erl", before);
    myFixture.type(c);
    myFixture.checkResult(after);
  }
}