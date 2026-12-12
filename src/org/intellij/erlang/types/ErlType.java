/*
 * Copyright 2012-2023 Sergey Ignatov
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

package org.intellij.erlang.types;

import com.intellij.openapi.util.RecursionManager;
import com.intellij.openapi.util.Ref;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiPolyVariantReference;
import com.intellij.psi.ResolveResult;
import com.intellij.psi.tree.IElementType;
import com.intellij.psi.util.PsiTreeUtil;
import org.intellij.erlang.ErlangTypes;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.List;

/**
 * Describes an Erlang type with optional type parameters.
 */
public class ErlType {
  public enum Kind {
    ANY,
    NONE, // empty type
    ATOM,
    BINARY,
    BIT_STRING, // also BIT_STRING is BINARY
    BOOLEAN,
    FLOAT,
    INTEGER,
    CHAR, // also CHAR is INTEGER
    NUMBER, // implies INTEGER|FLOAT
    LIST,
    STRING, // also STRING is LIST
    NIL, // also NIL is LIST
    MAP,
    PID,
    PORT,
    REF,
    TUPLE,
    FUN, // a generic function type, any arity, any return
  }

  public final Kind kind;

  public static final ErlType ANY_TYPE = new ErlType(Kind.ANY);
  public static final ErlType NONE_TYPE = new ErlType(Kind.NONE);
  public static final ErlType FLOAT_TYPE = new ErlType(Kind.FLOAT);
  public static final ErlType INTEGER_TYPE = new ErlType(Kind.INTEGER);
  public static final ErlType NUMBER_TYPE = new ErlType(Kind.NUMBER);
  public static final ErlType BINARY_TYPE = new ErlType(Kind.BINARY);
  public static final ErlType LIST_TYPE = new ErlType(Kind.LIST);
  public static final ErlType NIL_TYPE = new ErlType(Kind.NIL);
  public static final ErlType STRING_TYPE = new ErlType(Kind.STRING);
  public static final ErlType TUPLE_TYPE = new ErlType(Kind.TUPLE);
  public static final ErlType ATOM_TYPE = new ErlType(Kind.ATOM);
  public static final ErlType CHAR_TYPE = new ErlType(Kind.CHAR);
  public static final ErlType FUN_TYPE = new ErlType(Kind.FUN);

  public ErlType(Kind kind) {
    this.kind = kind;
  }

  @Override
  public String toString() {
    switch (kind) {
      case ANY -> {
        return "any()";
      }
      case NONE -> {
        return "none()";
      }
      case ATOM -> {
        return "atom()";
      }
      case BINARY -> {
        return "binary()";
      }
      case BIT_STRING -> {
        return "bit_string()";
      }
      case BOOLEAN -> {
        return "boolean()";
      }
      case FLOAT -> {
        return "float()";
      }
      case INTEGER -> {
        return "integer()";
      }
      case CHAR -> {
        return "char()";
      }
      case NUMBER -> {
        return "number()";
      }
      case LIST -> {
        return "list()"; // TODO: add type parameters
      }
      case STRING -> {
        return "string()";
      }
      case NIL -> {
        return "nil()";
      }
      case MAP -> {
        return "map()";
      }
      case PID -> {
        return "pid()";
      }
      case PORT -> {
        return "port()";
      }
      case REF -> {
        return "reference()";
      }
      case TUPLE -> {
        return "tuple()";
      }
      case FUN -> {
        return "fun()";
      }
      default -> {
        assert false : "Type kind=%s toString: Not implemented".formatted(kind);
        return "none()";
      }
    }
  }

  /**
   * Simple inference from expression type
   *
   * @return The inferred type
   */
  public static ErlType fromExpression(@Nullable ErlangExpression e) {
    if (e == null) return ANY_TYPE;

    final Ref<ErlType> result = Ref.create(ANY_TYPE);

    e.accept(new ErlangVisitor() {
      @Override
      public void visitParenthesizedExpression(@NotNull ErlangParenthesizedExpression o) {
        result.set(fromExpression(o.getExpression()));
      }

      @Override
      public void visitPrefixExpression(@NotNull ErlangPrefixExpression o) {
        if (o.getBnot() != null) {
          result.set(INTEGER_TYPE);
        }
        else if (o.getNot() != null) {
          result.set(ATOM_TYPE);
        }
        else {
          ErlType operandType = fromExpression(o.getExpression());
          if (operandType.equals(INTEGER_TYPE) || operandType.equals(CHAR_TYPE)) {
            result.set(INTEGER_TYPE);
          }
          else if (operandType.equals(FLOAT_TYPE)) {
            result.set(FLOAT_TYPE);
          }
        }
      }

      @Override
      public void visitMultiplicativeExpression(@NotNull ErlangMultiplicativeExpression o) {
        var firstChild = o.getFirstChild();
        var operator = PsiTreeUtil.skipWhitespacesAndCommentsForward(firstChild);

        if (operator == null) return;

        var operatorElementType = operator.getNode().getElementType();

        if (operatorElementType == ErlangTypes.ERL_OP_AR_DIV) {
          result.set(FLOAT_TYPE);
        }
        else if (operatorElementType == ErlangTypes.ERL_DIV ||
                 operatorElementType == ErlangTypes.ERL_REM ||
                 operatorElementType == ErlangTypes.ERL_BAND) {
          result.set(INTEGER_TYPE);
        }
        else if (operatorElementType == ErlangTypes.ERL_OP_AR_MUL) {
          var leftType = arithmeticOperandType(fromExpression(o.getLeft()));
          var rightType = arithmeticOperandType(fromExpression(o.getRight()));

          if (leftType.equals(rightType)) {
            result.set(leftType);
          }
          else if (leftType.equals(FLOAT_TYPE) || rightType.equals(FLOAT_TYPE)) {
            result.set(FLOAT_TYPE);
          }
        }
      }

      @Override
      public void visitFunctionCallExpression(@NotNull ErlangFunctionCallExpression o) {
        var reference = o.getReference();
        PsiElement element = reference.resolve();

        if (element instanceof ErlangFunction functionElement) {
          result.set(calculateFunctionType(functionElement));
        }
      }

      @Override
      public void visitBinaryExpression(@NotNull ErlangBinaryExpression o) {
        result.set(BINARY_TYPE);
      }

      @Override
      public void visitTupleExpression(@NotNull ErlangTupleExpression o) {
        result.set(TUPLE_TYPE);
      }

      @Override
      public void visitListExpression(@NotNull ErlangListExpression o) {
        result.set(LIST_TYPE);
      }

      @Override
      public void visitAdditiveExpression(@NotNull ErlangAdditiveExpression addExpr) {
        List<ErlangExpression> operands = addExpr.getExpressionList();
        ErlType type = arithmeticOperandType(fromExpression(addExpr.getLeft()));
        for (int i = 1; i < operands.size(); i++) {
          ErlType rightType = arithmeticOperandType(fromExpression(operands.get(i)));
          PsiElement op = PsiTreeUtil.skipWhitespacesAndCommentsForward(operands.get(i - 1));
          IElementType opType = op != null ? op.getNode().getElementType() : null;
          boolean plusOrMinus = opType == ErlangTypes.ERL_OP_PLUS || opType == ErlangTypes.ERL_OP_MINUS;
          if (type.equals(rightType)) continue;
          type = plusOrMinus && (type.equals(FLOAT_TYPE) && isNumericOrUnknown(rightType) ||
                                 rightType.equals(FLOAT_TYPE) && isNumericOrUnknown(type)) ? FLOAT_TYPE : ANY_TYPE;
        }
        if (operands.size() > 1) result.set(type);
      }

      @Override
      public void visitMaxExpression(@NotNull ErlangMaxExpression o) {
        if (o.getInteger() != null) {
          result.set(INTEGER_TYPE);
        }
        else if (o.getFloat() != null) {
          result.set(FLOAT_TYPE);
        }
        else if (o.getQAtom() != null) {
          result.set(fromQAtom(o.getQAtom()));
        }
        else if (o.getChar() != null) result.set(CHAR_TYPE);
      }

      @Override
      public void visitStringLiteral(@NotNull ErlangStringLiteral o) {
        result.set(STRING_TYPE);
      }

      @Override
      public void visitFunExpression(@NotNull ErlangFunExpression o) {
        result.set(FUN_TYPE);
      }
    });
    return result.get();
  }

  /**
   * A macro use is also a q_atom: ?MODULE and ?FUNCTION_NAME are atoms, and a macro without
   * parameters whose body is one expression has the type of that expression. When the use has
   * several possible definitions (branches of a conditional), they must all give the same type.
   */
  private static @NotNull ErlType fromQAtom(@NotNull ErlangQAtom qAtom) {
    if (qAtom.getAtom() != null) return ATOM_TYPE;
    ErlangMacros macros = qAtom.getMacros();
    ErlangMacrosName macrosName = macros != null ? macros.getMacrosName() : null;
    if (macrosName == null) return ANY_TYPE;
    String name = StringUtil.unquoteString(macrosName.getText(), '\'');
    if (name.equals("MODULE") || name.equals("FUNCTION_NAME")) return ATOM_TYPE;
    if (!(macros.getReference() instanceof PsiPolyVariantReference reference)) return ANY_TYPE;
    ErlType result = null;
    for (ResolveResult r : reference.multiResolve(false)) {
      ErlType type = fromMacrosDefinition(r.getElement());
      if (result != null && !result.equals(type)) return ANY_TYPE;
      result = type;
    }
    return result != null ? result : ANY_TYPE;
  }

  private static @NotNull ErlType fromMacrosDefinition(@Nullable PsiElement target) {
    if (!(target instanceof ErlangMacrosDefinition definition) || definition.getArgumentDefinitionList() != null) return ANY_TYPE;
    ErlangMacrosBody body = definition.getMacrosBody();
    List<ErlangExpression> expressions = body != null ? body.getExpressionList() : List.of();
    if (expressions.size() != 1) return ANY_TYPE;
    ErlType type = RecursionManager.doPreventingRecursion(definition, false, () -> fromExpression(expressions.getFirst()));
    return type != null ? type : ANY_TYPE;
  }

  private static boolean isNumericOrUnknown(@NotNull ErlType type) {
    return type.equals(INTEGER_TYPE) || type.equals(FLOAT_TYPE) || type.equals(NUMBER_TYPE) ||
           type.equals(CHAR_TYPE) || type.equals(ANY_TYPE);
  }

  /**
   * A char is an integer, and arithmetic on chars can leave the char() range, so it gives integer().
   */
  private static ErlType arithmeticOperandType(ErlType type) {
    return type.kind == Kind.CHAR ? INTEGER_TYPE : type;
  }

  /**
   * Create ErlType from a string representation ("integer" becomes INTEGER_TYPE), type params are ignored.
   *
   * @param text The string representation of the type
   * @return The type guessed or a null
   */
  public static @Nullable ErlType fromString(@Nullable String text) {
    if (text == null || text.equals("any")) return ANY_TYPE;

    if (text.equals("float")) return FLOAT_TYPE;
    if (text.equals("integer")) return INTEGER_TYPE;
    if (text.equals("number")) return NUMBER_TYPE;
    if (text.equals("binary")) return BINARY_TYPE;
    if (text.equals("list")) return LIST_TYPE;
    if (text.equals("[]") || text.equals("nil")) return NIL_TYPE;
    if (text.equals("string")) return STRING_TYPE;
    if (text.equals("tuple")) return TUPLE_TYPE;
    if (text.equals("atom")) return ATOM_TYPE;
    if (text.equals("char")) return CHAR_TYPE;
    if (text.equals("fun") || text.equals("function")) return FUN_TYPE;

    return null;
  }

  public boolean isSubtypeOf(ErlType other) {
    if (this.equals(other)) return true;
    if (other.kind == Kind.ANY) return true;
    if ((kind == Kind.FLOAT || kind == Kind.INTEGER || kind == Kind.CHAR) && other.kind == Kind.NUMBER) return true;
    if (kind == Kind.CHAR && other.kind == Kind.INTEGER) return true;
    if (kind == Kind.STRING && other.kind == Kind.LIST) return true;
    if (kind == Kind.NIL && other.kind == Kind.LIST) return true;

    return false;
  }

  @NotNull
  public static ErlType calculateFunctionType(@NotNull ErlangFunction function) {
    var spec = function.findSpecification();

    // TODO: Infer type properly
    if (spec == null) return ANY_TYPE;

    var signature = ErlangPsiImplUtil.getSignature(spec);

    if (signature == null) return ANY_TYPE;

    for (ErlangTypeSig typeSig : signature.getTypeSigList()) {
      var funType = typeSig.getFunType();
      var typeClause = funType.getTopTypeClause();
      var type = PsiTreeUtil.getChildOfType(typeClause, ErlangType.class);
      var typeRef = type != null ? type.getTypeRef() : null;
      String text = typeRef != null ? typeRef.getText() : null;
      ErlType expressionType = fromString(text);
      if (expressionType != null) return expressionType;
    }

    return ANY_TYPE;
  }

}
