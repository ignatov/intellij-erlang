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

package org.intellij.erlang.inspection;

import com.intellij.codeInsight.intention.IntentionAction;
import com.intellij.grazie.spellcheck.GrazieSpellCheckingInspection;
import com.intellij.spellchecker.inspections.SpellCheckingInspection;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.List;

public class ErlangSpellcheckingTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  public void setUp() throws Exception {
    super.setUp();
    myFixture.enableInspections(new GrazieSpellCheckingInspection());
  }

  public void testFunctionName() {
    doTest();
  }

  public void testAtom() {
    doTest();
  }

  public void testAtomTypoHasNoRenameFix() {
    myFixture.configureByText("a.erl", "-module(a).\n-export([foo/0]).\nfoo() -> asd<caret>asd.");
    myFixture.doHighlighting();
    List<String> texts = ContainerUtil.map(myFixture.getAvailableIntentions(), IntentionAction::getText);
    assertFalse(texts.toString(), ContainerUtil.exists(texts, t -> t.startsWith("Typo: Rename to")));
    assertTrue(texts.toString(), ContainerUtil.exists(texts, t -> t.equals("Fix typo")));
  }

  public void testQuotedAtomTypoHasNoRenameFix() {
    myFixture.configureByText("a.erl", "-module(a).\n-export([foo/0]).\nfoo() -> 'asd<caret>asd'.");
    myFixture.doHighlighting();
    List<String> texts = ContainerUtil.map(myFixture.getAvailableIntentions(), IntentionAction::getText);
    assertFalse(texts.toString(), ContainerUtil.exists(texts, t -> t.startsWith("Typo: Rename to")));
    assertTrue(texts.toString(), ContainerUtil.exists(texts, t -> t.equals("Fix typo")));
  }

  public void testFunctionNameTypoHasRenameFix() {
    myFixture.configureByText("a.erl", "-module(a).\n-export([foor/0]).\nfo<caret>or() -> ok.");
    myFixture.doHighlighting();
    assertNotEmpty(myFixture.filterAvailableIntentions("Typo: Rename to"));
  }

  private void doTest() {
    myFixture.testHighlighting(false, false, true, getTestName(true) + ".erl");
  }

  @Override
  protected String getTestDataPath() {
    return "testData/spellchecker/";
  }
}
