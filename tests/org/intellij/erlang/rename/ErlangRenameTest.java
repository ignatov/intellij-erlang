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

package org.intellij.erlang.rename;

import com.intellij.codeInsight.daemon.impl.HighlightInfo;
import com.intellij.lang.annotation.HighlightSeverity;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.psi.PsiFile;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.refactoring.BaseRefactoringProcessor;
import com.intellij.refactoring.rename.RenameUtil;
import com.intellij.refactoring.rename.inplace.MemberInplaceRenameHandler;
import com.intellij.testFramework.fixtures.CodeInsightTestUtil;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.inspection.ErlangIncorrectModuleNameInspection;
import org.intellij.erlang.macrolayer.ErlangMacroLayer;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.List;

public class ErlangRenameTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected String getTestDataPath() {
    return "testData/rename/";
  }

  public void testUnquotedFunction()  { doTest("bar"); }
  public void testQuotedFunction()    { doTest("bar"); }
  public void testQuoteFunctionName() { doTest("BAR"); }
  public void testMultiClauseFunction() { doTest("BAR"); }

  public void testMultiClauseFunctionInplace() {
    myFixture.configureByText("a.erl", "-module(a).\n-export([foo/1]).\nfo<caret>o(0) -> ok;\n'foo'(N) -> foo(N - 1).\n");
    CodeInsightTestUtil.doInlineRename(new MemberInplaceRenameHandler(), "bar", myFixture);
    myFixture.checkResult("-module(a).\n-export([bar/1]).\nbar(0) -> ok;\nbar(N) -> bar(N - 1).\n");
  }

  public void testImportedFunctionInExport() {
    myFixture.configureByFiles("importedFunctionInExport.erl", "importedFunctionInExportUser.erl");
    myFixture.renameElementAtCaret("bar");
    myFixture.checkResultByFile("importedFunctionInExport-after.erl");
    myFixture.checkResultByFile("importedFunctionInExportUser.erl", "importedFunctionInExportUser-after.erl", false);
  }

  // issue 2151: a function of the new name and the same arity already exists
  public void testFunctionToExistingFunctionIsAConflict() {
    String text = "-module(a).\n-export([foo/0, bar/0]).\nf<caret>oo() -> one.\nbar() -> two.\n";
    myFixture.configureByText("a.erl", text);
    try {
      myFixture.renameElementAtCaret("bar");
      fail("no conflict; the file is now:\n" + myFixture.getFile().getText());
    }
    catch (BaseRefactoringProcessor.ConflictsInTestsException e) {
      assertTrue(e.getMessages().toString(), e.getMessages().toString().contains("bar/0"));
    }
    myFixture.checkResult(text.replace("<caret>", ""));
  }

  public void testFunctionToExistingFunctionIsAConflictWithoutMacroLayer() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, getTestRootDisposable());
    testFunctionToExistingFunctionIsAConflict();
  }

  // issue 2199: the call hello() after setup?PAR, is no function of the source; rename from it renames the real hello/0
  public void testFunctionFromCallAfterSplitForm() {
    myFixture.configureByText("greet.erl", """
      -module(greet).
      -export([start/0, setup/0, hello/0]).
      -define(PAR, ()).
      start() -> setup?PAR, hel<caret>lo().
      setup() -> ok.
      hello() -> ok.
      """);
    myFixture.renameElementAtCaret("bye");
    myFixture.checkResult("""
      -module(greet).
      -export([start/0, setup/0, bye/0]).
      -define(PAR, ()).
      start() -> setup?PAR, bye().
      setup() -> ok.
      bye() -> ok.
      """);
  }

  // issue 2199: rename from the real hello/0 renames the call after setup?PAR, too
  public void testFunctionFromDeclarationAfterSplitForm() {
    myFixture.configureByText("greet.erl", """
      -module(greet).
      -export([start/0, setup/0, hello/0]).
      -define(PAR, ()).
      start() -> setup?PAR, hello().
      setup() -> ok.
      hel<caret>lo() -> ok.
      """);
    myFixture.renameElementAtCaret("bye");
    myFixture.checkResult("""
      -module(greet).
      -export([start/0, setup/0, bye/0]).
      -define(PAR, ()).
      start() -> setup?PAR, bye().
      setup() -> ok.
      bye() -> ok.
      """);
  }

  // issue 2199: in-place rename from the call after setup?PAR, renames the real hello/0
  public void testFunctionFromCallAfterSplitFormInplace() {
    myFixture.configureByText("greet.erl", """
      -module(greet).
      -export([start/0, setup/0, hello/0]).
      -define(PAR, ()).
      start() -> setup?PAR, hel<caret>lo().
      setup() -> ok.
      hello() -> ok.
      """);
    CodeInsightTestUtil.doInlineRename(new MemberInplaceRenameHandler(), "bye", myFixture);
    myFixture.checkResult("""
      -module(greet).
      -export([start/0, setup/0, bye/0]).
      -define(PAR, ()).
      start() -> setup?PAR, bye().
      setup() -> ok.
      bye() -> ok.
      """);
  }

  public void testFunctionToExistingNameOfOtherArityIsNoConflict() {
    myFixture.configureByText("a.erl", "-module(a).\n-export([foo/0, bar/1]).\nf<caret>oo() -> one.\nbar(X) -> X.\n");
    myFixture.renameElementAtCaret("bar");
    myFixture.checkResult("-module(a).\n-export([bar/0, bar/1]).\nbar() -> one.\nbar(X) -> X.\n");
  }

  public void testFunctionToExistingNameOfOtherArityIsNoConflictWithoutMacroLayer() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, getTestRootDisposable());
    testFunctionToExistingNameOfOtherArityIsNoConflict();
  }

  public void testFunctionToNameOfAlternativeInOtherConditionalBranchIsNoConflict() {
    myFixture.configureByText("a.erl", "-module(a).\n-export([foo/0]).\n-ifdef(X).\nbaz() -> one.\n-else.\nf<caret>oo() -> two.\n-endif.\n");
    myFixture.renameElementAtCaret("baz");
    myFixture.checkResult("-module(a).\n-export([baz/0]).\n-ifdef(X).\nbaz() -> one.\n-else.\nbaz() -> two.\n-endif.\n");
  }

  public void testFunctionToNameOfAlternativeInOtherConditionalBranchIsNoConflictWithoutMacroLayer() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, getTestRootDisposable());
    testFunctionToNameOfAlternativeInOtherConditionalBranchIsNoConflict();
  }

  public void testFunctionToExistingFunctionInSameConditionalBranchIsAConflict() {
    String text = "-module(a).\n-export([foo/0]).\n-ifdef(X).\nbaz() -> one.\nf<caret>oo() -> two.\n-else.\nbaz() -> three.\n-endif.\n";
    myFixture.configureByText("a.erl", text);
    try {
      myFixture.renameElementAtCaret("baz");
      fail("no conflict; the file is now:\n" + myFixture.getFile().getText());
    }
    catch (BaseRefactoringProcessor.ConflictsInTestsException e) {
      assertTrue(e.getMessages().toString(), e.getMessages().toString().contains("baz/0"));
    }
    myFixture.checkResult(text.replace("<caret>", ""));
  }

  public void testFunctionToNameOfAlternativeUnderOppositeIfdefIsNoConflict() {
    myFixture.configureByText("a.erl", "-module(a).\n-export([foo/0]).\n-ifdef(X).\nbaz() -> one.\n-endif.\n-ifndef(X).\nf<caret>oo() -> two.\n-endif.\n");
    myFixture.renameElementAtCaret("baz");
    myFixture.checkResult("-module(a).\n-export([baz/0]).\n-ifdef(X).\nbaz() -> one.\n-endif.\n-ifndef(X).\nbaz() -> two.\n-endif.\n");
  }

  public void testFunctionToNameOfAlternativeUnderOppositeIfdefIsNoConflictWithoutMacroLayer() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, getTestRootDisposable());
    testFunctionToNameOfAlternativeUnderOppositeIfdefIsNoConflict();
  }

  public void testFunctionToNameOfAlternativeInIfElifElseIsNoConflict() {
    myFixture.configureByText("a.erl", "-module(a).\n-export([foo/0]).\n-if(?OTP_RELEASE >= 27).\nbaz() -> one.\n" +
                                       "-elif(?OTP_RELEASE >= 25).\nf<caret>oo() -> two.\n-else.\nbaz() -> three.\n-endif.\n");
    myFixture.renameElementAtCaret("baz");
    myFixture.checkResult("-module(a).\n-export([baz/0]).\n-if(?OTP_RELEASE >= 27).\nbaz() -> one.\n" +
                          "-elif(?OTP_RELEASE >= 25).\nbaz() -> two.\n-else.\nbaz() -> three.\n-endif.\n");
  }

  public void testFunctionToExistingFunctionUnderIfdefOfOtherMacroIsAConflict() {
    assertRenameConflict("-module(a).\n-export([foo/0]).\n-ifdef(A).\nbaz() -> one.\n-endif.\n-ifdef(B).\nf<caret>oo() -> two.\n-endif.\n");
  }

  public void testFunctionToExistingFunctionUnderOppositeIfdefAfterDefineIsAConflict() {
    assertRenameConflict("-module(a).\n-export([foo/0]).\n-ifdef(X).\nbaz() -> one.\n-endif.\n-define(X, 1).\n" +
                         "-ifndef(X).\nf<caret>oo() -> two.\n-endif.\n");
  }

  public void testFunctionToExistingFunctionInClosedConditionalIsAConflict() {
    assertRenameConflict("-module(a).\n-export([foo/0]).\n-ifdef(X).\nbaz() -> one.\n-else.\nq() -> 2.\n-endif.\nf<caret>oo() -> two.\n");
  }

  private void assertRenameConflict(String text) {
    myFixture.configureByText("a.erl", text);
    try {
      myFixture.renameElementAtCaret("baz");
      fail("no conflict; the file is now:\n" + myFixture.getFile().getText());
    }
    catch (BaseRefactoringProcessor.ConflictsInTestsException e) {
      assertTrue(e.getMessages().toString(), e.getMessages().toString().contains("baz/0"));
    }
    myFixture.checkResult(text.replace("<caret>", ""));
  }

  public void testFunctionToExistingFunctionFromCallInOtherModuleIsAConflict() {
    myFixture.addFileToProject("a.erl", "-module(a).\n-export([foo/0, bar/0]).\nfoo() -> one.\nbar() -> two.\n");
    myFixture.configureByText("c.erl", "-module(c).\n-export([g/0]).\ng() -> {a:f<caret>oo(), a:bar()}.\n");
    try {
      myFixture.renameElementAtCaret("bar");
      fail("no conflict; c.erl is now:\n" + myFixture.getFile().getText());
    }
    catch (BaseRefactoringProcessor.ConflictsInTestsException e) {
      assertTrue(e.getMessages().toString(), e.getMessages().toString().contains("bar/0"));
    }
    myFixture.checkResult("c.erl", "-module(c).\n-export([g/0]).\ng() -> {a:foo(), a:bar()}.\n", false);
  }

  // issue 1561: ?MOD:t() names the type t of another module
  public void testTypeQualifiedWithOtherMacro() {
    myFixture.addFileToProject("other.erl", "-module(other).\n-export_type([t/0]).\n-type t() :: atom().\n");
    myFixture.testRename("typeQualifiedWithOtherMacro.erl", "typeQualifiedWithOtherMacro-after.erl", "zz");
  }

  public void testTypeQualifiedWithOtherMacroWithoutMacroLayer() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, getTestRootDisposable());
    testTypeQualifiedWithOtherMacro();
  }

  public void testUnquotedMacro()     { doTest("bar"); }
  public void testQuotedMacro()       { doTest("bar"); }
  public void testUnderscoreMacro()   { doTest("Foo"); }
  public void testMacrosInAttrs()     { doTest("BAR"); }

  // issue 2263: erlc accepts -define('a\'b', 1).
  public void testMacroToNameWithSingleQuote() {
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\n-define(FO<caret>O, 1).\nf() -> ?FOO.\n");
    myFixture.renameElementAtCaret("a'b");
    myFixture.checkResult("-module(a).\n-export([f/0]).\n-define('a\\'b', 1).\nf() -> ?'a\\'b'.\n");
  }

  // issue 2263: erlc accepts -define('\\', 2).
  public void testMacroToNameWithBackslash() {
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\n-define(FO<caret>O, 2).\nf() -> ?FOO.\n");
    myFixture.renameElementAtCaret("\\");
    myFixture.checkResult("-module(a).\n-export([f/0]).\n-define('\\\\', 2).\nf() -> ?'\\\\'.\n");
  }

  public void testMacroWithDirectivesAndBareUseToQuotedEscapedName() {
    myFixture.configureByText("a.erl",
                              "-module(a).\n-export([f/0, foo/0]).\n" +
                              "-define(P<caret>AR, ()).\n" +
                              "-ifdef(PAR).\n" +
                              "f() -> foo?PAR.\n" +
                              "-undef(PAR).\n" +
                              "-endif.\n" +
                              "foo() -> ok.\n");
    myFixture.renameElementAtCaret("a'\\b");
    myFixture.checkResult("-module(a).\n-export([f/0, foo/0]).\n" +
                          "-define('a\\'\\\\b', ()).\n" +
                          "-ifdef('a\\'\\\\b').\n" +
                          "f() -> foo?'a\\'\\\\b'.\n" +
                          "-undef('a\\'\\\\b').\n" +
                          "-endif.\n" +
                          "foo() -> ok.\n");
  }

  public void testMacroRenameAlreadyQuotedEscapedAndBack() {
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\n-define(FOO, 1).\nf() -> ?FO<caret>O.\n");
    myFixture.renameElementAtCaret("'a\\'b'");
    myFixture.checkResult("-module(a).\n-export([f/0]).\n-define('a\\'b', 1).\nf() -> ?'a\\'b'.\n");
    assertNotNull(myFixture.getReferenceAtCaretPositionWithAssertion().resolve());
    myFixture.renameElementAtCaret("BAR");
    myFixture.checkResult("-module(a).\n-export([f/0]).\n-define(BAR, 1).\nf() -> ?BAR.\n");
  }
  
  public void testMultiTarget()       { doTest("Bar"); }
  public void testMultiTargetMacro()  { doTest("BAR"); }
  public void testTypedMacroRecordField() { doTest("uid"); }
  public void testTypedMacroRecordFieldFromUsage() { doTest("uid"); }
  public void testMacroNamedTypedRecordFieldFromUsage() { doTest("uid"); }
  public void testCaseHeadVariable()  { doTest("Renamed"); }
  public void testCaseHeadRematch()            { doTest("New"); }
  public void testCaseHeadRematchArgument()    { doTest("New"); }
  // #1649: the generator X is a new variable that shadows the parameter X
  public void testGeneratorVariableShadowsParameter() { doTest("New"); }
  public void testGeneratorVariableShadowsParameterMap()    { doTest("New"); } // issue 1649
  public void testGeneratorVariableShadowsParameterBinary() { doTest("New"); } // issue 1649
  public void testCaseHeadRematchFromClause()  { doTest("New"); }
  public void testCaseHeadRematchInLaterCase() { doTest("New"); }
  public void testCaseHeadPattern()            { doTest("New"); }
  public void testCaseHeadPatternFromPattern() { doTest("New"); }
  public void testMaybeBindingInCallArgument() { doTest("New"); } // issue 1664
  public void testCaseClauseRematchTwice()     { doTest("New"); }
  public void testCaseClauseBodyRematchTwice() { doTest("New"); }
  public void testCaseClauseNestedCasePattern() { doTest("New"); }
  public void testCaseClauseNestedCaseTwoClauses() { doTest("New"); }
  public void testNamedFunShadowsFromCall()     { doTest("New"); }
  public void testNamedFunShadowsFromOuter()    { doTest("New"); }
  public void testNamedFunShadowsCaseHead()     { doTest("New"); }

  public void testMapKeyInFunHeadBody()           { doTest("Key2"); }
  public void testMapKeyInFunHeadBodyFromKey()    { doTest("Key2"); }
  public void testMapKeyInFunHeadBodyFromBody()   { doTest("Key2"); }
  public void testMapKeyInFunHeadGuard()          { doTest("Key2"); }
  public void testMapKeyInNestedFunHeads()        { doTest("Key2"); }
  public void testMapKeyInNestedFunHeadsFromOuter() { doTest("Key2"); }
  public void testComputedBinarySize()            { doTest("Sz"); } // issue 1736

  public void testNamedFunName()                  { doTest("Fact"); }
  public void testNamedFunShadowingArgument()     { doTest("Arg"); }
  public void testAnonymousFunLaterClauseVariable() { doTest("Zz"); }
  public void testGeneratorExpressionVariable()   { doTest("Zz"); } // issue 1641
  public void testGeneratorTemplateVariable()     { doTest("Zz"); } // issue 1641
  public void testLaterGeneratorPatternVariable() { doTest("Zz"); } // issue 1641
  public void testFilterVariableAfterTwoGenerators() { doTest("Zz"); } // issue 1641
  public void testGeneratorMapKeyFromEarlierGenerator() { doTest("Zz"); } // issue 1641
  public void testGeneratorMapKeyRenamedFromKey() { doTest("Zz"); } // issue 1641
  public void testFunArgumentShadowsGeneratorVariable() { doTest("Zz"); } // issue 1652
  public void testGeneratorVariableShadowedByFunArgument() { doTest("Zz"); } // issue 1652
  public void testFunHeadRepeatedVariable() { doTest("New"); } // issue 1640
  public void testFunHeadRepeatedVariableFromSecond() { doTest("B"); } // issue 1640
  public void testFunInRecordFieldDefault() { doTest("New"); } // issue 2230
  public void testFunArgShadowsOtherCaseClause() { doTest("New"); } // issue 1654
  public void testComprehensionVarShadowsOtherCaseClause() { doTest("New"); } // issue 1654
  public void testCaseVarUsedInFunOfOtherClause() { doTest("New"); } // issue 1654
  public void testCaseVarUsedInComprehensionOfOtherClause() { doTest("New"); } // issue 1654
  public void testCaseVarUsedInFunOfLaterClause() { doTest("New"); } // issue 1654
  public void testCatchClassVarAssignment()       { doTest("New"); } // issue 1648

  public void testTryCatchClauseVariableIsolated() { // issue 2300
    myFixture.configureByText("a.erl", "-export([f/0]).\nf() -> try ok catch error:<caret>R -> R; throw:R -> ok end.\n");
    myFixture.renameElementAtCaret("Reason");
    myFixture.checkResult("-export([f/0]).\nf() -> try ok catch error:Reason -> Reason; throw:R -> ok end.\n");
  }

  public void testCallArgumentVariableIsolated() { // issue 2336
    myFixture.configureByText("a.erl", "-export([m/1]).\nm(F) -> F(case 1 of <caret>V -> V end, V).\n");
    myFixture.renameElementAtCaret("W");
    myFixture.checkResult("-export([m/1]).\nm(F) -> F(case 1 of W -> W end, V).\n");
  }

  public void testZeroArgMacroCallArgumentVariableIsolated() { // issue 2336
    myFixture.configureByText("a.erl", "-export([w/0, foo/2]).\n-define(F, foo).\nw() -> ?F(<caret>V = 1, V).\nfoo(_, _) -> ok.\n");
    assertEmpty(myFixture.findUsages(myFixture.getElementAtCaret()));
    myFixture.renameElementAtCaret("W");
    myFixture.checkResult("-export([w/0, foo/2]).\n-define(F, foo).\nw() -> ?F(W = 1, V).\nfoo(_, _) -> ok.\n");
  }

  public void testCallArgumentVariableVisibleAfterCall() { // issue 2336
    myFixture.configureByText("a.erl", "-export([d/1]).\nd(F) -> F(<caret>V = 1, 2), V.\n");
    assertSize(1, myFixture.findUsages(myFixture.getElementAtCaret()));
    myFixture.renameElementAtCaret("W");
    myFixture.checkResult("-export([d/1]).\nd(F) -> F(W = 1, 2), W.\n");
  }

  public void testCallArgumentResolvesToOuterParameter() { // issue 2336
    myFixture.configureByText("a.erl", "-export([i/2]).\ni(F, <caret>V) -> F(case 1 of V -> V end, V).\n");
    myFixture.renameElementAtCaret("W");
    myFixture.checkResult("-export([i/2]).\ni(F, W) -> F(case 1 of W -> W end, W).\n");
  }

  public void testCallArgumentParallelBindings() { // issue 2336
    myFixture.configureByText("a.erl", "-export([f/3]).\nf(F, A, B) -> F(<caret>V = A, V = B).\n");
    assertSize(1, myFixture.findUsages(myFixture.getElementAtCaret()));
    myFixture.renameElementAtCaret("W");
    myFixture.checkResult("-export([f/3]).\nf(F, A, B) -> F(W = A, W = B).\n");
  }

  public void testCallArgumentParallelCaseAndMatchBindings() { // issue 2336
    myFixture.configureByText("a.erl", "-export([f/3]).\nf(F, A, B) -> F(case A of <caret>V -> 1 end, V = B).\n");
    myFixture.renameElementAtCaret("W");
    myFixture.checkResult("-export([f/3]).\nf(F, A, B) -> F(case A of W -> 1 end, W = B).\n");
  }

  public void testBinaryOperandParallelBindings() { // issue 2380
    myFixture.configureByText("a.erl", "-export([f/2]).\nf(A, B) -> (<caret>Y = A) + (Y = B), Y.\n");
    assertSize(2, myFixture.findUsages(myFixture.getElementAtCaret()));
    myFixture.renameElementAtCaret("Z");
    myFixture.checkResult("-export([f/2]).\nf(A, B) -> (Z = A) + (Z = B), Z.\n");
  }

  public void testBinaryOperandVariableIsolated() { // issue 2380
    myFixture.configureByText("a.erl", "-export([f/1]).\nid(X) -> X.\nf(A) -> id(case A of <caret>Y -> ok end) + Y.\n");
    myFixture.renameElementAtCaret("Z");
    myFixture.checkResult("-export([f/1]).\nid(X) -> X.\nf(A) -> id(case A of Z -> ok end) + Y.\n");
  }

  public void testBinaryOperandAssignVariableIsolated() { // issue 2380
    myFixture.configureByText("a.erl", "-export([g/1]).\ng(A) -> (<caret>Y = A) + Y.\n");
    assertEmpty(myFixture.findUsages(myFixture.getElementAtCaret()));
    myFixture.renameElementAtCaret("Z");
    myFixture.checkResult("-export([g/1]).\ng(A) -> (Z = A) + Y.\n");
  }

  public void testBinaryOperandVariableVisibleAfterExpression() { // issue 2380
    myFixture.configureByText("a.erl", "-export([f/1]).\nf(A) -> (<caret>Y = A) + 1, Y.\n");
    assertSize(1, myFixture.findUsages(myFixture.getElementAtCaret()));
    myFixture.renameElementAtCaret("Z");
    myFixture.checkResult("-export([f/1]).\nf(A) -> (Z = A) + 1, Z.\n");
  }

  public void testBinaryOperandResolvesToOuterParameter() { // issue 2380
    myFixture.configureByText("a.erl", "-export([f/2]).\nid(X) -> X.\nf(A, <caret>Y) -> id(case A of Y -> ok end) + Y.\n");
    myFixture.renameElementAtCaret("Z");
    myFixture.checkResult("-export([f/2]).\nid(X) -> X.\nf(A, Z) -> id(case A of Z -> ok end) + Z.\n");
  }

  public void testBinaryOperandShortCircuitBindings() { // issue 2380
    myFixture.configureByText("a.erl", "-export([f/1]).\nf(A) -> (<caret>Y = A) andalso Y.\n");
    assertSize(1, myFixture.findUsages(myFixture.getElementAtCaret()));
    myFixture.renameElementAtCaret("Z");
    myFixture.checkResult("-export([f/1]).\nf(A) -> (Z = A) andalso Z.\n");
  }

  public void testTryCatchClauseVariableInCaseIsolated() { // issue 2300
    myFixture.configureByText("a.erl", """
      -export([f/1]).
      f(A) ->
        case A of
          1 -> try ok catch error:<caret>R -> R; throw:R -> ok end;
          2 -> try ok catch error:R -> R end
        end.
      """);
    myFixture.renameElementAtCaret("Reason");
    myFixture.checkResult("""
      -export([f/1]).
      f(A) ->
        case A of
          1 -> try ok catch error:Reason -> Reason; throw:R -> ok end;
          2 -> try ok catch error:R -> R end
        end.
      """);
  }

  public void testTryCatchClauseOuterVariable() { // issue 2300
    myFixture.configureByText("a.erl", "-export([f/1]).\nf(<caret>R) -> try ok catch error:R -> ok; throw:R -> R end.\n");
    myFixture.renameElementAtCaret("Reason");
    myFixture.checkResult("-export([f/1]).\nf(Reason) -> try ok catch error:Reason -> ok; throw:Reason -> Reason end.\n");
  }

  public void testReceiveSharedVariableRename() { // issue 2300
    myFixture.configureByText("a.erl", "-export([f/0]).\nf() -> receive {a, X} -> ok; {b, X} -> X end, <caret>X.\n");
    myFixture.renameElementAtCaret("Zz");
    myFixture.checkResult("-export([f/0]).\nf() -> receive {a, Zz} -> ok; {b, Zz} -> Zz end, Zz.\n");
  }

  public void testCaseHeadAndBodyRematchRename() { // issue 2320
    myFixture.configureByText("a.erl", "-export([i/2]).\ni(<caret>X, F) -> case X = F() of _ -> X = 1 end.\n");
    myFixture.renameElementAtCaret("Y");
    myFixture.checkResult("-export([i/2]).\ni(Y, F) -> case Y = F() of _ -> Y = 1 end.\n");

    myFixture.configureByText("b.erl", "-export([i/2]).\ni(X, F) -> case <caret>X = F() of _ -> X = 1 end.\n");
    myFixture.renameElementAtCaret("Y");
    myFixture.checkResult("-export([i/2]).\ni(Y, F) -> case Y = F() of _ -> Y = 1 end.\n");
  }
  public void testCaseClausePatternTwice()        { doTest("Zz"); } // issue 1650
  public void testMatchLeftSeesEarlierBinding()   { doTest("Zz"); } // issue 1650
  public void testMatchLeftSeesEarlierCasePattern() { doTest("Zz"); } // issue 1650
  public void testMapCompKeyValueRematch() { doTest("New"); } // issue 1668
  public void testListCompTemplateRematch() { doTest("New"); } // issue 1668
  public void testCompFilterBinding() { doTest("New"); } // issue 1668
  public void testCompFilterCaseFromGenerator() { doTest("Zz"); } // issue 1668
  public void testCompFilterCaseFromTemplate() { doTest("Zz"); } // issue 1668
  public void testCompFilterReceiveFromGenerator() { doTest("Zz"); } // issue 1668
  public void testCompFilterReceiveFromTemplate() { doTest("Zz"); } // issue 1668

  // issue 1295: a chain of n left-associative operators is a PSI tree n levels deep
  public void testLongOperatorChain() {
    String chain = " + 1".repeat(12000);
    myFixture.configureByText("chain_12000.erl", "-module(chain_12000).\n-export([f/0]).\n<caret>f() -> 1" + chain + ".\n");
    myFixture.renameElementAtCaret("g");
    myFixture.checkResult("-module(chain_12000).\n-export([g/0]).\ng() -> 1" + chain + ".\n");
  }
  
  // issue 1580: renaming a function replaces the name of each clause separately, so the time grows with the square of the clauses
  public void testManyClausesFunctionScalesLinearly() {
    renameManyClauses(500);
    long small = renameManyClauses(1500);
    long large = renameManyClauses(6000);
    assertTrue("renaming 4x as many clauses took " + small + " ms and " + large + " ms (" + large / Math.max(1, small) + "x)",
               large < 8 * Math.max(small, 100));
  }

  private long renameManyClauses(int n) {
    StringBuilder before = new StringBuilder("-module(scale_clauses).\n-export([f/1]).\n");
    StringBuilder after = new StringBuilder("-module(scale_clauses).\n-export([g/1]).\n");
    for (int i = 0; i < n; i++) {
      before.append(i == 0 ? "<caret>" : "").append("f(").append(i).append(") -> ").append(i).append(";\n");
      after.append("g(").append(i).append(") -> ").append(i).append(";\n");
    }
    myFixture.configureByText("scale_clauses.erl", before.append("f(_) -> ok.\n").toString());
    long start = System.nanoTime();
    myFixture.renameElementAtCaret("g");
    long ms = (System.nanoTime() - start) / 1_000_000;
    myFixture.checkResult(after.append("g(_) -> ok.\n").toString());
    return ms;
  }

  public void testRecordFromDefinition() {
    myFixture.configureByText("a.erl", "-record(<caret>foo, {a}).\nf() -> #foo{a = 1}.\n");
    myFixture.renameElementAtCaret("bar");
    myFixture.checkResult("-record(bar, {a}).\nf() -> #bar{a = 1}.\n");
  }

  // issue 1669: since OTP 29 #Foo{} and #when{} name the records 'Foo' and 'when'
  public void testRecordNamedLikeVariable() {
    myFixture.configureByText("a.erl", "-record('Fo<caret>o', {a}).\nf(R) -> {#Foo{a = 1}, R#Foo.a, R#Foo{a = 2}}.\n");
    myFixture.renameElementAtCaret("bar");
    myFixture.checkResult("-record(bar, {a}).\nf(R) -> {#bar{a = 1}, R#bar.a, R#bar{a = 2}}.\n");
  }

  public void testRecordNamedLikeReservedWordFromUsage() {
    myFixture.configureByText("a.erl", "-record('when', {a}).\nf(R) -> {#wh<caret>en{a = 1}, R#when.a, R#when{a = 2}}.\n");
    myFixture.renameElementAtCaret("Bar");
    myFixture.checkResult("-record('Bar', {a}).\nf(R) -> {#'Bar'{a = 1}, R#'Bar'.a, R#'Bar'{a = 2}}.\n");
  }

  public void testRecordNamedLikeVariableInHeader() {
    myFixture.addFileToProject("b.erl", "-module(b).\n-include(\"a.hrl\").\nf() -> #Foo{}.\n");
    myFixture.configureByText("a.hrl", "-record('F<caret>oo', {}).\n");
    myFixture.renameElementAtCaret("bar");
    myFixture.checkResult("-record(bar, {}).\n");
    myFixture.checkResult("b.erl", "-module(b).\n-include(\"a.hrl\").\nf() -> #bar{}.\n", false);
  }

  public void testRecordFieldUsedInRecordType() {
    myFixture.configureByText("a.erl", "-record(r, {<caret>a, b}).\n-type t() :: #r{a :: integer()}.\nf() -> #r{a = 1}.\n");
    myFixture.renameElementAtCaret("c");
    myFixture.checkResult("-record(r, {c, b}).\n-type t() :: #r{c :: integer()}.\nf() -> #r{c = 1}.\n");
  }

  public void testRecordFieldToReservedWord() { // issue 2371
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\n-record(r, {<caret>stop, b}).\nf() -> #r{stop = 1}.\n");
    myFixture.renameElementAtCaret("end");
    myFixture.checkResult("-module(a).\n-export([f/0]).\n-record(r, {'end', b}).\nf() -> #r{'end' = 1}.\n");
  }

  public void testTypeFromDefinition() {
    myFixture.configureByText("a.erl", "-type <caret>foo() :: ok.\n-spec f() -> foo().\nf() -> ok.\n");
    myFixture.renameElementAtCaret("bar");
    myFixture.checkResult("-type bar() :: ok.\n-spec f() -> bar().\nf() -> ok.\n");
  }

  public void testTypeToReservedWord() { // issue 2371
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\n-type <caret>t() :: ok.\n-spec f() -> t().\nf() -> ok.\n");
    myFixture.renameElementAtCaret("end");
    myFixture.checkResult("-module(a).\n-export([f/0]).\n-type 'end'() :: ok.\n-spec f() -> 'end'().\nf() -> ok.\n");
  }

  // issue 1554: atoms with the name of the type are not uses of the type
  public void testTypeNotRenamedInAtomsOfTheSameName() {
    myFixture.configureByText("a.erl", "-type <caret>foo() :: [].\n-type t() :: foo | {foo} | foo().\n");
    myFixture.renameElementAtCaret("bar");
    myFixture.checkResult("-type bar() :: [].\n-type t() :: foo | {foo} | bar().\n");
  }

  // issue 1992: rename started on an atom inside a type renames the atom, as it does when started in a body
  public void testAtomInType() {
    myFixture.configureByText("a.erl", "-type t() :: o<caret>k | {ok}.\nf() -> ok.\n");
    myFixture.renameElementAtCaret("done");
    myFixture.checkResult("-type t() :: done | {done}.\nf() -> done.\n");
  }

  public void testAtomInTypeWithTheNameOfAType() {
    myFixture.configureByText("a.erl", "-type foo() :: [].\n-type t() :: f<caret>oo | {foo} | foo().\nf() -> foo.\n");
    myFixture.renameElementAtCaret("bar");
    myFixture.checkResult("-type foo() :: [].\n-type t() :: bar | {bar} | foo().\nf() -> bar.\n");
  }

  public void testAtomInBodyRenamesAtomsInType() {
    myFixture.configureByText("a.erl", "-type t() :: ok | {ok}.\nf() -> o<caret>k.\n");
    myFixture.renameElementAtCaret("done");
    myFixture.checkResult("-type t() :: done | {done}.\nf() -> done.\n");
  }

  public void testModuleToQuotedName() { doTest("'moduleToQuotedName-after'", true); }
  public void testUnquotedModule()     { doTest("unquotedModule-after", true); }
  public void testQuotedModule()       { doTest("quotedModule-after", true); }

  public void testFileRenameToErl()          { doFileRenameTest("fileRenameToErlNew.erl"); }
  public void testFileRenameToUpperCaseErl() { doFileRenameTest("fileRenameToUpperCaseErlNew.ERL"); }
  public void testFileRenameToBak()          { doFileRenameTest("fileRenameToBak.erl.bak"); }
  public void testFileRenameToHrl()          { doFileRenameTest("fileRenameToHrlNew.hrl"); }
  public void testFileRenameToSameNameHrl()  { doFileRenameTest("fileRenameToSameNameHrl.hrl"); }

  public void testFileRenameToErlWithReferences() { doFileRenameWithReferencesTest("fileRenameToErlWithReferencesNew.erl"); }
  public void testFileRenameToBakWithReferences() { doFileRenameWithReferencesTest("fileRenameToBakWithReferences.erl.bak"); }

  public void testIncludedHeaderRename() {
    PsiFile header = myFixture.addFileToProject("header.hrl", "-define(HEADER, 1).\n");
    PsiFile includer = myFixture.addFileToProject("includer.erl", "-module(includer).\n-include(\"header.hrl\").\n");
    myFixture.renameElement(header, "renamed.hrl");
    assertEquals("-module(includer).\n-include(\"renamed.hrl\").\n", includer.getText());
  }

  public void testFileRenameToBakAndBack() {
    myFixture.configureByFile(getTestName(true) + ".erl");
    myFixture.renameElement(myFixture.getFile(), getTestName(true) + ".erl.bak");
    myFixture.renameElement(myFixture.getFile(), getTestName(true) + ".erl");
    assertEquals(getTestName(true) + ".erl", myFixture.getFile().getName());
    assertInstanceOf(myFixture.getFile(), ErlangFile.class);
    myFixture.checkResultByFile(getTestName(true) + "-after.erl");
  }

  public void testFileRenameToHrlHasNoIncorrectModuleName() {
    myFixture.configureByText("abc.erl", "-module(abc).\n\nf() -> ok.\n");
    myFixture.renameElement(myFixture.getFile(), "def.hrl");
    assertEquals("def.hrl", myFixture.getFile().getName());
    myFixture.enableInspections(ErlangIncorrectModuleNameInspection.class);
    List<HighlightInfo> infos = myFixture.doHighlighting(HighlightSeverity.WARNING);
    assertEmpty(ContainerUtil.filter(infos, info -> info.getDescription() != null && info.getDescription().startsWith("Module with name")));
  }

  public void testFileRenameToReservedWord() { // issue 2371
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\nf() -> ok.\n");
    myFixture.renameElement(myFixture.getFile(), "receive.erl");
    assertEquals("receive.erl", myFixture.getFile().getName());
    myFixture.checkResult("-module('receive').\n-export([f/0]).\nf() -> ok.\n");
  }

  public void testFileRenameToReservedWordWithReferences() { // issue 2371
    myFixture.addFileToProject("b.erl", "-module(b).\n-export([g/0]).\ng() -> a:f().\n");
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\nf() -> ok.\n");
    myFixture.renameElement(myFixture.getFile(), "receive.erl");
    assertEquals("receive.erl", myFixture.getFile().getName());
    myFixture.checkResult("-module('receive').\n-export([f/0]).\nf() -> ok.\n");
    myFixture.checkResult("b.erl", "-module(b).\n-export([g/0]).\ng() -> 'receive':f().\n", false);
    myFixture.enableInspections(ErlangIncorrectModuleNameInspection.class);
    List<HighlightInfo> infos = myFixture.doHighlighting(HighlightSeverity.WARNING);
    assertEmpty(ContainerUtil.filter(infos, info -> info.getDescription() != null && info.getDescription().startsWith("Module with name")));
  }

  public void testFunctionToReservedWord() { // issue 2371
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\n<caret>foo(1) -> ok;\nfoo(2) -> ok.\nf() -> foo(1).\n");
    myFixture.renameElementAtCaret("case");
    myFixture.checkResult("-module(a).\n-export([f/0]).\n'case'(1) -> ok;\n'case'(2) -> ok.\nf() -> 'case'(1).\n");
  }

  public void testRecordToReservedWord() { // issue 2371
    myFixture.configureByText("a.erl", "-module(a).\n-export([f/0]).\n-record(<caret>r, {a}).\nf() -> #r{a = 1}.\n");
    myFixture.renameElementAtCaret("after");
    myFixture.checkResult("-module(a).\n-export([f/0]).\n-record('after', {a}).\nf() -> #'after'{a = 1}.\n");
  }

  public void testRenameInputValidatorAcceptsReservedWords() { // issue 2371
    PsiFile file = myFixture.configureByText("a.erl",
      "-module(a).\n-record(r, {stop}).\n-type t() :: ok.\nf() -> ok.\n");
    ErlangModule module = PsiTreeUtil.findChildOfType(file, ErlangModule.class);
    ErlangRecordDefinition record = PsiTreeUtil.findChildOfType(file, ErlangRecordDefinition.class);
    ErlangTypedExpr field = PsiTreeUtil.findChildOfType(file, ErlangTypedExpr.class);
    ErlangTypeDefinition type = PsiTreeUtil.findChildOfType(file, ErlangTypeDefinition.class);
    ErlangFunction function = PsiTreeUtil.findChildOfType(file, ErlangFunction.class);
    assertNotNull(module);
    assertNotNull(record);
    assertNotNull(field);
    assertNotNull(type);
    assertNotNull(function);

    assertTrue(RenameUtil.isValidName(getProject(), field, "end"));
    assertTrue(RenameUtil.isValidName(getProject(), field, "'end'"));
    assertFalse(RenameUtil.isValidName(getProject(), field, "a'b"));

    assertTrue(RenameUtil.isValidName(getProject(), type, "end"));
    assertTrue(RenameUtil.isValidName(getProject(), type, "'end'"));
    assertFalse(RenameUtil.isValidName(getProject(), type, "a'b"));

    assertTrue(RenameUtil.isValidName(getProject(), function, "case"));
    assertTrue(RenameUtil.isValidName(getProject(), function, "'case'"));
    assertFalse(RenameUtil.isValidName(getProject(), function, "a'b"));

    assertTrue(RenameUtil.isValidName(getProject(), record, "after"));
    assertTrue(RenameUtil.isValidName(getProject(), module, "receive"));
    assertFalse(RenameUtil.isValidName(getProject(), module, "a/b"));
  }

  private void doFileRenameTest(String newFileName) {
    myFixture.configureByFile(getTestName(true) + ".erl");
    myFixture.renameElement(myFixture.getFile(), newFileName);
    assertEquals(newFileName, myFixture.getFile().getName());
    myFixture.checkResultByFile(getTestName(true) + "-after.erl");
  }

  private void doFileRenameWithReferencesTest(String newFileName) {
    String caller = getTestName(true) + "Caller";
    myFixture.configureByFiles(getTestName(true) + ".erl", caller + ".erl");
    myFixture.renameElement(myFixture.getFile(), newFileName);
    assertEquals(newFileName, myFixture.getFile().getName());
    myFixture.checkResultByFile(caller + ".erl", caller + "-after.erl", false);
    myFixture.checkResultByFile(getTestName(true) + "-after.erl");
  }

  private void doTest(String newName) {
    doTest(newName, false);
  }

  private void doTest(String newName, boolean isRenameModuleTest) {
    myFixture.testRename(getTestName(true) + ".erl", getTestName(true) + "-after.erl", newName);
    if (isRenameModuleTest) {
      assertEquals(StringUtil.unquoteString(newName, '\'') + ".erl", myFixture.getFile().getName());
    }
  }

  public void testFunctionToNameOfAlternativeInIfElifBranchIsNoConflict() {
    myFixture.configureByText("a.erl", "-module(a).\n-export([foo/0]).\n-if(true).\nbaz() -> one.\n-elif(false).\nf<caret>oo() -> two.\n-else.\nqux() -> three.\n-endif.\n");
    myFixture.renameElementAtCaret("baz");
    myFixture.checkResult("-module(a).\n-export([baz/0]).\n-if(true).\nbaz() -> one.\n-elif(false).\nbaz() -> two.\n-else.\nqux() -> three.\n-endif.\n");
  }

  public void testFunctionToExistingFunctionInSeparateIfBlocksIsAConflict() {
    assertRenameConflict("-module(a).\n-export([foo/0]).\n-if(true).\nbaz() -> one.\n-endif.\n-ifndef(X).\nf<caret>oo() -> two.\n-endif.\n");
  }

  public void testFunctionToExistingFunctionWithBranchIndexAboveOneIsAConflict() {
    assertRenameConflict("-module(a).\n-export([foo/0]).\n-if(false).\nq() -> 0.\n-elif(false).\nr() -> 1.\n-else.\nbaz() -> one.\n-endif.\n" +
                         "-ifdef(X).\nf<caret>oo() -> two.\n-endif.\n");
    assertRenameConflict("-module(a).\n-export([foo/0]).\n-ifdef(X).\nbaz() -> one.\n-endif.\n" +
                         "-if(false).\nq() -> 0.\n-elif(false).\nr() -> 1.\n-else.\nf<caret>oo() -> two.\n-endif.\n");
  }

  public void testFunctionToNameOfAlternativeUnderOppositeIfdefFirstBeforeSecondIsNoConflict() {
    myFixture.configureByText("a.erl", "-module(a).\n-export([foo/0]).\n-ifdef(X).\nf<caret>oo() -> one.\n-endif.\n-ifndef(X).\nbaz() -> two.\n-endif.\n");
    myFixture.renameElementAtCaret("baz");
    myFixture.checkResult("-module(a).\n-export([baz/0]).\n-ifdef(X).\nbaz() -> one.\n-endif.\n-ifndef(X).\nbaz() -> two.\n-endif.\n");
  }

  public void testFunctionToNameOfAlternativeUnderSameIfdefWithElseIsNoConflict() {
    myFixture.configureByText("a.erl", "-module(a).\n-export([foo/0]).\n-ifdef(X).\nbaz() -> one.\n-endif.\n-ifdef(X).\nq() -> 0.\n-else.\nf<caret>oo() -> two.\n-endif.\n");
    myFixture.renameElementAtCaret("baz");
    myFixture.checkResult("-module(a).\n-export([baz/0]).\n-ifdef(X).\nbaz() -> one.\n-endif.\n-ifdef(X).\nq() -> 0.\n-else.\nbaz() -> two.\n-endif.\n");

    myFixture.configureByText("b.erl", "-module(b).\n-export([foo/0]).\n-ifdef(X).\nq() -> 0.\n-else.\nbaz() -> one.\n-endif.\n-ifdef(X).\nf<caret>oo() -> two.\n-endif.\n");
    myFixture.renameElementAtCaret("baz");
    myFixture.checkResult("-module(b).\n-export([baz/0]).\n-ifdef(X).\nq() -> 0.\n-else.\nbaz() -> one.\n-endif.\n-ifdef(X).\nbaz() -> two.\n-endif.\n");
  }

  public void testFunctionToExistingFunctionUnderSamePolarityIfdefIsAConflict() {
    assertRenameConflict("-module(a).\n-export([foo/0]).\n-ifdef(X).\nbaz() -> one.\n-endif.\n-ifdef(X).\nf<caret>oo() -> two.\n-endif.\n");
  }

  public void testFunctionToExistingFunctionUnderDifferentMacroIfdefIsAConflict() {
    assertRenameConflict("-module(a).\n-export([foo/0]).\n-ifdef(X).\nbaz() -> one.\n-endif.\n-ifndef(Y).\nf<caret>oo() -> two.\n-endif.\n");
  }

  public void testFunctionToNameOfAlternativeUnderOppositeIfdefWithOtherDefineAndUndefIsNoConflict() {
    myFixture.configureByText("a.erl", "-module(a).\n-vsn(1).\n-export([foo/0]).\n-ifdef(X).\nbaz() -> one.\n-endif.\n-define(OTHER, 1).\n-undef(OTHER).\n-ifndef(X).\nf<caret>oo() -> two.\n-endif.\n");
    myFixture.renameElementAtCaret("baz");
    myFixture.checkResult("-module(a).\n-vsn(1).\n-export([baz/0]).\n-ifdef(X).\nbaz() -> one.\n-endif.\n-define(OTHER, 1).\n-undef(OTHER).\n-ifndef(X).\nbaz() -> two.\n-endif.\n");
  }

  public void testFunctionToExistingFunctionUnderOppositeIfdefAfterUndefIsAConflict() {
    assertRenameConflict("-module(a).\n-export([foo/0]).\n-ifdef(X).\nbaz() -> one.\n-endif.\n-undef(X).\n-ifndef(X).\nf<caret>oo() -> two.\n-endif.\n");
  }

  public void testVariableRenameWithoutMacroLayer() {
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.OFF, getTestRootDisposable());
    myFixture.configureByText("a.erl", "-module(a).\nf(X<caret>) -> X + 1.\n");
    myFixture.renameElementAtCaret("Y");
    myFixture.checkResult("-module(a).\nf(Y) -> Y + 1.\n");
  }
}
