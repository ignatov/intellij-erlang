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

package org.intellij.erlang;

import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.testIntegration.TestFinder;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.ArrayList;
import java.util.Collection;
import java.util.List;

public class ErlangTestFinderTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private final TestFinder myFinder = new ErlangTestFinder();

  public void testFindTestsForModule() {
    myFixture.addFileToProject("foo_test.erl", "-module(foo_test).");
    myFixture.addFileToProject("foo_tests.erl", "-module(foo_tests).");
    myFixture.addFileToProject("bar_tests.erl", "-module(bar_tests).");
    myFixture.addFileToProject("foo_test.hrl", "");
    PsiFile file = myFixture.configureByText("foo.erl", "-module(foo).\nf() -> o<caret>k.");
    assertSameElements(names(myFinder.findTestsForClass(elementAtCaret())), "foo_test.erl", "foo_tests.erl");
    assertSameElements(names(myFinder.findTestsForClass(file)), "foo_test.erl", "foo_tests.erl");
  }

  public void testFindTestsForModuleWithoutTests() {
    myFixture.addFileToProject("bar_tests.erl", "-module(bar_tests).");
    PsiFile file = myFixture.configureByText("foo.erl", "-module(foo).");
    assertEmpty(myFinder.findTestsForClass(file));
  }

  public void testFindModuleForTestsSuffix() {
    myFixture.addFileToProject("foo.erl", "-module(foo).");
    myFixture.addFileToProject("foo_test.erl", "-module(foo_test).");
    myFixture.addFileToProject("foo_tests.hrl", "");
    myFixture.configureByText("foo_tests.erl", "-module(foo_tests).\nf() -> o<caret>k.");
    assertSameElements(names(myFinder.findClassesForTest(elementAtCaret())), "foo.erl");
  }

  public void testFindModuleForTestSuffix() {
    myFixture.addFileToProject("foo.erl", "-module(foo).");
    myFixture.addFileToProject("foo_te.erl", "-module(foo_te).");
    PsiFile file = myFixture.configureByText("foo_test.erl", "-module(foo_test).");
    assertSameElements(names(myFinder.findClassesForTest(file)), "foo.erl");
  }

  public void testFindModuleForTestWithoutModule() {
    myFixture.addFileToProject("bar.erl", "-module(bar).");
    PsiFile file = myFixture.configureByText("foo_tests.erl", "-module(foo_tests).");
    assertEmpty(myFinder.findClassesForTest(file));
  }

  public void testFindModuleForNonTestName() {
    myFixture.addFileToProject("fo.erl", "-module(fo).");
    myFixture.addFileToProject("foo_test.erl", "-module(foo_test).");
    PsiFile file = myFixture.configureByText("foo.erl", "-module(foo).");
    assertEmpty(myFinder.findClassesForTest(file));
  }

  public void testNonErlangFile() {
    myFixture.addFileToProject("foo.erl", "-module(foo).");
    myFixture.addFileToProject("foo_tests.erl", "-module(foo_tests).");
    PsiFile file = myFixture.configureByText("foo_tests.txt", "foo");
    assertEmpty(myFinder.findTestsForClass(file));
    assertEmpty(myFinder.findClassesForTest(file));
    assertFalse(myFinder.isTest(file));
  }

  public void testFindSourceElement() {
    PsiFile file = myFixture.configureByText("foo.erl", "-module(foo).\nf() -> o<caret>k.");
    assertSame(file, myFinder.findSourceElement(elementAtCaret()));
  }

  public void testIsTest() {
    PsiFile test = myFixture.configureByText("foo_tests.erl", "-module(foo_tests).\n-include_lib(\"eunit/include/eunit.hrl\").\nf_test() -> ok.");
    PsiFile module = myFixture.addFileToProject("foo.erl", "-module(foo).\nf() -> ok.");
    assertTrue(myFinder.isTest(test));
    assertFalse(myFinder.isTest(module));
  }

  private PsiElement elementAtCaret() {
    PsiElement element = myFixture.getFile().findElementAt(myFixture.getCaretOffset());
    assertNotNull(element);
    return element;
  }

  private static List<String> names(Collection<PsiElement> elements) {
    List<String> result = new ArrayList<>();
    for (PsiElement element : elements) {
      assertInstanceOf(element, PsiFile.class);
      result.add(((PsiFile) element).getName());
    }
    return result;
  }
}
