/*
 * Copyright 2012-2014 Sergey Ignatov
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

package org.intellij.erlang.findUsages;

import org.intellij.erlang.macrolayer.ErlangMacroLayer;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

public class ErlangFindUsagesTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected String getTestDataPath() {
    return "testData/find-usages/";
  }

  public void testFunctionUsagesInSingleFile()    { doTest(4); }
  public void testFunctionUsagesInMultipleFiles() { doTest(5, "functionUsagesInSingleFile.erl");}
  public void testImportedFunctionUsages()        { doTest(3, "importedFunctionUser.erl"); }
  public void testBinaryWidthIsNotAVarDef()       { doTest(2, "binaryWidthIsNotAVarDef.erl");}
  public void testNativeRecordUsagesInSingleFile()    { doTest(3); }
  public void testNativeRecordUsagesInMultipleFiles() { doTest(6, "nativeRecordUsagesInSingleFile.erl"); }
  public void testNativeRecordFieldUsages()           { doTest(3); }
  public void testMapKeyInFunHeadBody()               { doTest(2); }
  public void testMapKeyInFunHeadGuard()              { doTest(2); }
  public void testMapKeyInNestedFunHeads()            { doTest(2); }
  public void testTypedMacroRecordFieldUsages()       { doTest(1); }
  public void testTypedMacroRecordFieldUsagesFromUsage() { doTest(2); }
  public void testMacroNamedTypedRecordField()         { doTest(2); }
  public void testMacroNamedTypedRecordFieldInTypedBody() { doTest(2); }
  public void testCaseHeadVariable()                  { doTest(3); }
  public void testCaseHeadRematch()                   { doTest(2); }
  public void testCaseHeadRematchArgument()           { doTest(3); }

  public void testCaseHeadAndBodyRematchUsages() { // issue 2320
    myFixture.configureByText("a.erl", "-export([i/2]).\ni(<caret>X, F) -> case X = F() of _ -> X = 1 end.\n");
    assertEquals(2, myFixture.findUsages(myFixture.getElementAtCaret()).size());
  }
  public void testFunHeadRepeatedVariable()           { doTest(2); } // issue 1640
  public void testFunInRecordFieldDefault()           { doTest(2); } // issue 2230
  public void testFunInRecordFieldDefaultOtherField() { doTest(1); } // issue 2230
  public void testFunInRecordFieldDefaultWithModule() { doTest(2); } // issue 2230

  public void testTryCatchClauseVariable() { // issue 2300
    myFixture.configureByText("a.erl", "-export([f/0]).\nf() -> try ok catch error:<caret>R -> R; throw:R -> ok end.\n");
    assertEquals(1, myFixture.findUsages(myFixture.getElementAtCaret()).size());
  }

  public void testTryCatchClauseVariableInCase() { // issue 2300
    myFixture.configureByText("a.erl", """
      -export([f/1]).
      f(A) ->
        case A of
          1 -> try ok catch error:<caret>R -> R; throw:R -> ok end;
          2 -> try ok catch error:R -> R end
        end.
      """);
    // inside a case, fromTheSameCaseExpression also matches the declaration itself (1) plus its body use (1),
    // and must not match R in the sibling catch clause or the other case branch
    var usages = myFixture.findUsages(myFixture.getElementAtCaret());
    assertEquals(2, usages.size());
    for (var usage : usages) {
      int offset = usage.getNavigationOffset();
      assertTrue("unexpected usage at offset " + offset, offset < myFixture.getFile().getText().indexOf("throw:R"));
    }
  }

  public void testMaybeElseClauseVariable() { // issue 2379
    myFixture.configureByText("a.erl", "-export([f/1]).\nf(A) -> maybe <caret>X ?= A, X else {error, X} -> X end.\n");
    var bodyUsages = myFixture.findUsages(myFixture.getElementAtCaret());
    assertEquals(1, bodyUsages.size());
    for (var usage : bodyUsages) {
      assertTrue("unexpected usage at offset " + usage.getNavigationOffset(),
                 usage.getNavigationOffset() < myFixture.getFile().getText().indexOf("else"));
    }

    myFixture.configureByText("b.erl", "-export([f/1]).\nf(A) -> maybe X ?= A, X else {error, <caret>X} -> X end.\n");
    var elseUsages = myFixture.findUsages(myFixture.getElementAtCaret());
    assertEquals(2, elseUsages.size());
    for (var usage : elseUsages) {
      assertTrue("unexpected usage at offset " + usage.getNavigationOffset(),
                 usage.getNavigationOffset() > myFixture.getFile().getText().indexOf("else"));
    }
  }

  public void testMaybeVariableInCase() { // issue 2379
    myFixture.configureByText("a.erl", """
      -export([f/1]).
      f(A) ->
        case A of
          1 -> maybe <caret>X ?= A, X else {error, X} -> X end;
          2 -> maybe X ?= A, X end
        end.
      """);
    var usages = myFixture.findUsages(myFixture.getElementAtCaret());
    assertEquals(2, usages.size());
    for (var usage : usages) {
      int offset = usage.getNavigationOffset();
      assertTrue("unexpected usage at offset " + offset, offset < myFixture.getFile().getText().indexOf("else"));
    }
  }

  // issue 1295: a chain of n left-associative operators is a PSI tree n levels deep
  public void testLongOperatorChain() {
    myFixture.configureByText("chain_12000.erl",
                              "-module(chain_12000).\n-export([<caret>f/0]).\nf() -> 1" + " + 1".repeat(12000) + ".\n");
    assertEquals(1, myFixture.findUsages(myFixture.getElementAtCaret()).size());
  }

  public void testRecordFieldUsedInRecordType() {
    myFixture.configureByText("a.erl", "-record(r, {<caret>a, b}).\n-type t() :: #r{a :: integer()}.\nf() -> #r{a = 1}.\n");
    assertEquals(2, myFixture.findUsages(myFixture.getElementAtCaret()).size());
  }

  // issue 1992: started on an atom in a type, as in a body, find usages lists every ok atom
  public void testAtomInType() {
    myFixture.configureByText("a.erl", "-type t() :: o<caret>k | {ok}.\nf() -> ok.\n");
    assertEquals(3, myFixture.findUsages(myFixture.getElementAtCaret()).size());
  }

  public void testAtomInBodyFindsAtomsInType() {
    myFixture.configureByText("a.erl", "-type t() :: ok | {ok}.\nf() -> o<caret>k.\n");
    assertEquals(3, myFixture.findUsages(myFixture.getElementAtCaret()).size());
  }

  // issue 1990: the atom of a -define body that the macro's uses expand to a type is a usage of that type
  public void testTypeNamedThroughMacro() {
    // the IDE searches off the UI thread; findUsages of the fixture runs on it
    ErlangMacroLayer.setEdtBuildForTests(true, getTestRootDisposable());
    myFixture.configureByText("a.erl", """
      -module(a).
      -export_type([t/0]).
      -define(N, foo).
      -type <caret>foo() :: [].
      -type t() :: ?N().
      """);
    assertEquals(1, myFixture.findUsages(myFixture.getElementAtCaret()).size());
  }

//TODO enable these tests when reference search will make use of custom WordsScanner implementations
//  public void testEmptyAtomFunctionInSingleFile()    { doTest(2); }
//  public void testEmptyAtomFunctionInMultipleFiles() { doTest(3, "emptyAtomFunctionInSingleFile.erl"); }

  private void doTest(int expectedResult, String ... extraFiles) {
    String[] files = new String[1 + extraFiles.length];
    files[0] = getTestName(true) + ".erl";
    System.arraycopy(extraFiles, 0, files, 1, extraFiles.length);
    assertEquals(expectedResult, myFixture.testFindUsages(files).size());
  }
}
