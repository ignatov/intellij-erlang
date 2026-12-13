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

package org.intellij.erlang.psi;

import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.types.ErlType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.List;
import java.util.Objects;

public class ErlTypeTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  public void testToStringOfKinds() {
    assertEquals("any()", new ErlType(ErlType.Kind.ANY).toString());
    assertEquals("none()", new ErlType(ErlType.Kind.NONE).toString());
    assertEquals("atom()", new ErlType(ErlType.Kind.ATOM).toString());
    assertEquals("binary()", new ErlType(ErlType.Kind.BINARY).toString());
    assertEquals("boolean()", new ErlType(ErlType.Kind.BOOLEAN).toString());
    assertEquals("float()", new ErlType(ErlType.Kind.FLOAT).toString());
    assertEquals("integer()", new ErlType(ErlType.Kind.INTEGER).toString());
    assertEquals("char()", new ErlType(ErlType.Kind.CHAR).toString());
    assertEquals("number()", new ErlType(ErlType.Kind.NUMBER).toString());
    assertEquals("list()", new ErlType(ErlType.Kind.LIST).toString());
    assertEquals("string()", new ErlType(ErlType.Kind.STRING).toString());
    assertEquals("nil()", new ErlType(ErlType.Kind.NIL).toString());
    assertEquals("map()", new ErlType(ErlType.Kind.MAP).toString());
    assertEquals("pid()", new ErlType(ErlType.Kind.PID).toString());
    assertEquals("port()", new ErlType(ErlType.Kind.PORT).toString());
    assertEquals("reference()", new ErlType(ErlType.Kind.REF).toString());
    assertEquals("tuple()", new ErlType(ErlType.Kind.TUPLE).toString());
    assertEquals("fun()", new ErlType(ErlType.Kind.FUN).toString());
  }

  public void testFromString() {
    assertSame(ErlType.ANY_TYPE, ErlType.fromString(null));
    assertSame(ErlType.ANY_TYPE, ErlType.fromString("any"));
    assertSame(ErlType.FLOAT_TYPE, ErlType.fromString("float"));
    assertSame(ErlType.INTEGER_TYPE, ErlType.fromString("integer"));
    assertSame(ErlType.NUMBER_TYPE, ErlType.fromString("number"));
    assertSame(ErlType.BINARY_TYPE, ErlType.fromString("binary"));
    assertSame(ErlType.LIST_TYPE, ErlType.fromString("list"));
    assertSame(ErlType.NIL_TYPE, ErlType.fromString("[]"));
    assertSame(ErlType.NIL_TYPE, ErlType.fromString("nil"));
    assertSame(ErlType.STRING_TYPE, ErlType.fromString("string"));
    assertSame(ErlType.TUPLE_TYPE, ErlType.fromString("tuple"));
    assertSame(ErlType.ATOM_TYPE, ErlType.fromString("atom"));
    assertSame(ErlType.CHAR_TYPE, ErlType.fromString("char"));
    assertSame(ErlType.FUN_TYPE, ErlType.fromString("fun"));
    assertNull(ErlType.fromString("pid"));
  }

  public void testIsSubtypeOf() {
    assertTrue(ErlType.INTEGER_TYPE.isSubtypeOf(ErlType.INTEGER_TYPE));
    assertTrue(ErlType.ATOM_TYPE.isSubtypeOf(ErlType.ANY_TYPE));
    assertTrue(ErlType.INTEGER_TYPE.isSubtypeOf(ErlType.NUMBER_TYPE));
    assertTrue(ErlType.FLOAT_TYPE.isSubtypeOf(ErlType.NUMBER_TYPE));
    assertTrue(ErlType.STRING_TYPE.isSubtypeOf(ErlType.LIST_TYPE));
    assertTrue(ErlType.NIL_TYPE.isSubtypeOf(ErlType.LIST_TYPE));
    assertFalse(ErlType.NUMBER_TYPE.isSubtypeOf(ErlType.INTEGER_TYPE));
    assertFalse(ErlType.LIST_TYPE.isSubtypeOf(ErlType.STRING_TYPE));
    assertFalse(ErlType.ATOM_TYPE.isSubtypeOf(ErlType.TUPLE_TYPE));
    assertFalse(ErlType.INTEGER_TYPE.isSubtypeOf(ErlType.FLOAT_TYPE));
    assertFalse(ErlType.STRING_TYPE.isSubtypeOf(ErlType.ATOM_TYPE));
    assertTrue(ErlType.CHAR_TYPE.isSubtypeOf(ErlType.INTEGER_TYPE));
    assertTrue(ErlType.CHAR_TYPE.isSubtypeOf(ErlType.NUMBER_TYPE));
    assertFalse(ErlType.INTEGER_TYPE.isSubtypeOf(ErlType.CHAR_TYPE));
    assertFalse(ErlType.CHAR_TYPE.isSubtypeOf(ErlType.FLOAT_TYPE));
  }

  public void testFromNullExpression() {
    assertSame(ErlType.ANY_TYPE, ErlType.fromExpression(null));
  }

  public void testFromParenthesizedExpression() {
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("(1)"));
  }

  public void testFromDivision() {
    assertSame(ErlType.FLOAT_TYPE, typeOfBody("4 / 2"));
  }

  public void testFromProductOfSameTypes() {
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("2 * 3"));
  }

  public void testFromProductWithFloatLeftOperand() {
    assertSame(ErlType.FLOAT_TYPE, typeOfBody("2.0 * X", "X"));
  }

  public void testFromProductWithFloatRightOperand() {
    assertSame(ErlType.FLOAT_TYPE, typeOfBody("X * 2.0", "X"));
  }

  public void testFromProductOfIntegerAndAtomIsUnknown() {
    assertSame(ErlType.ANY_TYPE, typeOfBody("2 * a"));
  }

  public void testFromIntegerDivision() {
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("7 div 2"));
  }

  public void testFromIntegerOperatorsWithUnknownOperand() {
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("X div 2", "X"));
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("X rem 2", "X"));
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("X band 3", "X"));
  }

  // issue 2020: $a * $b is the integer 9506, not a char()
  public void testFromProductOfCharsIsInteger() {
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("$a * $b"));
  }

  public void testFromSumAndDifferenceOfCharsIsInteger() {
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("$a + $b"));
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("$b - $a"));
  }

  public void testFromCharAndIntegerArithmeticIsInteger() {
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("$a + 1"));
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("2 * $a"));
  }

  public void testFromCharAndFloatArithmetic() {
    assertSame(ErlType.FLOAT_TYPE, typeOfBody("$a * 2.0"));
    assertSame(ErlType.FLOAT_TYPE, typeOfBody("$a + 1.0"));
    assertSame(ErlType.FLOAT_TYPE, typeOfBody("$a - 1.0"));
  }

  public void testFromSumOfSameTypes() {
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("1 + 2"));
  }

  public void testFromSumOfDifferentTypesIsUnknown() {
    assertSame(ErlType.ANY_TYPE, typeOfBody("1 + a"));
  }

  public void testFromSumOfIntegerAndFloat() {
    assertSame(ErlType.FLOAT_TYPE, typeOfBody("1 + 2.0"));
    assertSame(ErlType.FLOAT_TYPE, typeOfBody("2.0 + 1"));
  }

  public void testFromDifferenceOfIntegerAndFloat() {
    assertSame(ErlType.FLOAT_TYPE, typeOfBody("1 - 2.0"));
  }

  public void testFromSumOfIntegerAndFloatProduct() {
    assertSame(ErlType.FLOAT_TYPE, typeOfBody("1 + 2 * 3.0"));
  }

  public void testFromSumOfUnknownAndFloat() {
    assertSame(ErlType.FLOAT_TYPE, typeOfBody("X + 2.0", "X"));
  }

  public void testFromSumOfUnknownAndIntegerIsUnknown() {
    assertSame(ErlType.ANY_TYPE, typeOfBody("X + 2", "X"));
  }

  public void testFromSumOfFloatAndAtomIsUnknown() {
    assertSame(ErlType.ANY_TYPE, typeOfBody("2.0 + a"));
  }

  public void testFromBitwiseOrOfIntegerAndFloatIsUnknown() {
    assertSame(ErlType.ANY_TYPE, typeOfBody("1 bor 2.0"));
  }

  public void testFromNegatedNumbers() {
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("-2"));
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("+2"));
    assertSame(ErlType.FLOAT_TYPE, typeOfBody("-3.0"));
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("-$a"));
  }

  public void testFromProductWithNegatedOperand() {
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("-2 * 3"));
    assertSame(ErlType.FLOAT_TYPE, typeOfBody("2 * -3.0"));
  }

  public void testFromSumWithNegatedOperand() {
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("-1 + 2"));
  }

  public void testFromNegatedNonNumberIsUnknown() {
    assertSame(ErlType.ANY_TYPE, typeOfBody("-X", "X"));
    assertSame(ErlType.ANY_TYPE, typeOfBody("-a"));
  }

  public void testFromBnotAndNot() {
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("bnot X", "X"));
    assertSame(ErlType.ATOM_TYPE, typeOfBody("not X", "X"));
  }

  public void testFromLiterals() {
    assertSame(ErlType.INTEGER_TYPE, typeOfBody("1"));
    assertSame(ErlType.FLOAT_TYPE, typeOfBody("1.5"));
    assertSame(ErlType.ATOM_TYPE, typeOfBody("ok"));
    assertSame(ErlType.CHAR_TYPE, typeOfBody("$a"));
    assertSame(ErlType.STRING_TYPE, typeOfBody("\"abc\""));
    assertSame(ErlType.BINARY_TYPE, typeOfBody("<<1>>"));
    assertSame(ErlType.TUPLE_TYPE, typeOfBody("{1, 2}"));
    assertSame(ErlType.LIST_TYPE, typeOfBody("[1, 2]"));
    assertSame(ErlType.FUN_TYPE, typeOfBody("fun() -> ok end"));
  }

  public void testFromCallOfFunctionWithSpec() {
    myFixture.configureByText("a.erl", """
      -spec helper() -> integer().
      helper() -> 1.
      f() -> helper().
      """);
    assertSame(ErlType.INTEGER_TYPE, ErlType.fromExpression(lastExpressionOf("f")));
  }

  public void testFromCallOfFunctionWithSpecOfOtherReturnType() {
    myFixture.configureByText("a.erl", """
      -spec helper() -> pid().
      helper() -> self().
      f() -> helper().
      """);
    assertSame(ErlType.ANY_TYPE, ErlType.fromExpression(lastExpressionOf("f")));
  }

  public void testFromCallOfFunctionWithSpecOfTupleReturnType() {
    myFixture.configureByText("a.erl", """
      -spec helper() -> {integer()}.
      helper() -> {1}.
      f() -> helper().
      """);
    assertSame(ErlType.ANY_TYPE, ErlType.fromExpression(lastExpressionOf("f")));
  }

  public void testFromCallOfFunctionWithSpecOfUnionReturnType() {
    myFixture.configureByText("a.erl", """
      -spec helper(boolean()) -> integer() | atom().
      helper(true) -> 1;
      helper(false) -> ok.
      f() -> helper(true).
      """);
    assertSame(ErlType.ANY_TYPE, ErlType.fromExpression(lastExpressionOf("f")));
  }

  public void testFromCallOfFunctionWithoutSpec() {
    myFixture.configureByText("a.erl", """
      helper() -> 1.
      f() -> helper().
      """);
    assertSame(ErlType.ANY_TYPE, ErlType.fromExpression(lastExpressionOf("f")));
  }

  public void testFromCallOfUnknownFunction() {
    myFixture.configureByText("a.erl", "f() -> unknown().");
    assertSame(ErlType.ANY_TYPE, ErlType.fromExpression(lastExpressionOf("f")));
  }

  // issue 2112: ?TIMEOUT expands to 5000, an integer, so a bare macro use is not an atom
  public void testFromMacroUseIsNotAtom() {
    myFixture.configureByText("a.erl", """
      -define(TIMEOUT, 5000).
      f() -> ?TIMEOUT.
      """);
    assertNotSame(ErlType.ATOM_TYPE, ErlType.fromExpression(lastExpressionOf("f")));
  }

  public void testFromModuleMacroIsAtom() {
    assertSame(ErlType.ATOM_TYPE, typeOfBody("?MODULE"));
  }

  public void testFromFunctionNameMacroIsAtom() {
    assertSame(ErlType.ATOM_TYPE, typeOfBody("?FUNCTION_NAME"));
  }

  public void testFromQuotedModuleMacroIsAtom() {
    assertSame(ErlType.ATOM_TYPE, typeOfBody("?'MODULE'"));
  }

  public void testFromAtomMacroIsAtom() {
    myFixture.configureByText("a.erl", """
      -define(MODE, normal).
      f() -> ?MODE.
      """);
    assertSame(ErlType.ATOM_TYPE, ErlType.fromExpression(lastExpressionOf("f")));
  }

  public void testFromMacroDefinedAsModuleMacroIsAtom() {
    myFixture.configureByText("a.erl", """
      -define(SERVER, ?MODULE).
      f() -> ?SERVER.
      """);
    assertSame(ErlType.ATOM_TYPE, ErlType.fromExpression(lastExpressionOf("f")));
  }

  public void testFromIntegerMacroIsInteger() {
    myFixture.configureByText("a.erl", """
      -define(TIMEOUT, 5000).
      f() -> ?TIMEOUT.
      """);
    assertSame(ErlType.INTEGER_TYPE, ErlType.fromExpression(lastExpressionOf("f")));
  }

  public void testFromRecursiveMacroIsAny() {
    myFixture.configureByText("a.erl", """
      -define(A, ?B).
      -define(B, ?A).
      f() -> ?A.
      """);
    assertSame(ErlType.ANY_TYPE, ErlType.fromExpression(lastExpressionOf("f")));
  }

  public void testFromMacroWithSeveralExpressionsIsAny() {
    myFixture.configureByText("a.erl", """
      -define(TWO, a, b).
      f() -> ?TWO.
      """);
    assertSame(ErlType.ANY_TYPE, ErlType.fromExpression(lastExpressionOf("f")));
  }

  public void testFromMacroDefinedAsAtomInBothBranchesIsAtom() {
    myFixture.configureByText("a.erl", """
      -ifdef(debug).
      -define(LEVEL, debug).
      -else.
      -define(LEVEL, info).
      -endif.
      f() -> ?LEVEL.
      """);
    assertSame(ErlType.ATOM_TYPE, ErlType.fromExpression(lastExpressionOf("f")));
  }

  public void testFromMacroWithDifferentTypesInBranchesIsAny() {
    myFixture.configureByText("a.erl", """
      -ifdef(debug).
      -define(LEVEL, 1).
      -else.
      -define(LEVEL, normal).
      -endif.
      f() -> ?LEVEL.
      """);
    assertSame(ErlType.ANY_TYPE, ErlType.fromExpression(lastExpressionOf("f")));
  }

  public void testFromMacroWithBodyThatIsNotOneExpressionIsAny() {
    for (String body : List.of("a; b", "a -> b", "1 +", "a when true", "a :: atom()", "a b", "1 2")) {
      myFixture.configureByText("a.erl", "-define(M, " + body + ").\nf() -> ?M.\n");
      assertSame(body, ErlType.ANY_TYPE, ErlType.fromExpression(lastExpressionOf("f")));
    }
  }

  private ErlType typeOfBody(String body) {
    return typeOfBody(body, "");
  }

  private ErlType typeOfBody(String body, String args) {
    myFixture.configureByText("a.erl", "f(" + args + ") -> " + body + ".");
    return ErlType.fromExpression(lastExpressionOf("f"));
  }

  private ErlangExpression lastExpressionOf(String functionName) {
    ErlangFile file = (ErlangFile) myFixture.getFile();
    ErlangFunction function = Objects.requireNonNull(ContainerUtil.find(file.getFunctions(), f -> functionName.equals(f.getName())));
    ErlangClauseBody body = Objects.requireNonNull(function.getFunctionClauseList().getFirst().getClauseBody());
    return ContainerUtil.getLastItem(body.getExpressionList());
  }
}
