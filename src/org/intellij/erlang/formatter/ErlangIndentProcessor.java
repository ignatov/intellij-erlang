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

package org.intellij.erlang.formatter;

import com.intellij.application.options.CodeStyle;
import com.intellij.formatting.Indent;
import com.intellij.lang.ASTNode;
import com.intellij.openapi.util.TextRange;
import com.intellij.psi.PsiComment;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiWhiteSpace;
import com.intellij.psi.TokenType;
import com.intellij.psi.formatter.FormatterUtil;
import com.intellij.psi.tree.IElementType;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.ErlangParserDefinition;
import org.intellij.erlang.formatter.settings.ErlangCodeStyleSettings;
import org.intellij.erlang.psi.ErlangArgumentDefinition;
import org.intellij.erlang.psi.ErlangExpression;
import org.intellij.erlang.psi.ErlangFunctionClause;
import org.intellij.erlang.psi.ErlangListOpExpression;
import org.intellij.erlang.psi.ErlangParenthesizedExpression;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.Set;

import static org.intellij.erlang.ErlangTypes.*;

public class ErlangIndentProcessor {
  private static final Set<IElementType> BIN_OPERATORS = ContainerUtil.newHashSet(
    ERL_OP_PLUS, ERL_OP_MINUS, ERL_OP_AR_MUL, ERL_OP_AR_DIV, ERL_REM,
    ERL_OR, ERL_XOR, ERL_BOR, ERL_BXOR, ERL_BSL, ERL_BSR, ERL_AND,
    ERL_BAND, ERL_OP_EQ_EQ, ERL_OP_DIV_EQ, ERL_OP_EQ_COL_EQ, ERL_OP_EQ_DIV_EQ,
    ERL_OP_LT, ERL_OP_EQ_LT, ERL_OP_GT, ERL_OP_GT_EQ, ERL_OP_LT_EQ,
    ERL_OP_EQ, ERL_OP_EXL, ERL_OP_LT_MINUS, ERL_ANDALSO, ERL_ORELSE
  );
  private final ErlangCodeStyleSettings myErlangSettings;
  private final int myTabSize;
  @Nullable private final TextRange myAdjustedRange;

  /**
   * @param adjustedRange the range whose lines get their indent adjusted (Enter, Auto-Indent Lines), or null on Reformat Code
   */
  public ErlangIndentProcessor(@NotNull ErlangCodeStyleSettings erlangSettings, int tabSize, @Nullable TextRange adjustedRange) {
    myErlangSettings = erlangSettings;
    myTabSize = Math.max(tabSize, 1);
    myAdjustedRange = adjustedRange;
  }

  public Indent getChildIndent(ASTNode node, int binaryExpressionIndex) {
    if (binaryExpressionIndex > 0) return Indent.getNormalIndent();

    IElementType elementType = node.getElementType();
    ASTNode parent = node.getTreeParent();
    IElementType parentType = parent != null ? parent.getElementType() : null;
    ASTNode grandfather = parent != null ? parent.getTreeParent() : null;
    IElementType grandfatherType = grandfather != null ? grandfather.getElementType() : null;
    ASTNode prevSibling = FormatterUtil.getPreviousNonWhitespaceSibling(node);
    IElementType prevSiblingElementType = prevSibling != null ? prevSibling.getElementType() : null;

    if (parent == null || parent.getTreeParent() == null) {
      ASTNode function = getFunctionEndingInCommaBeforeFileLevelPeriod(node);
      return function != null ? getIndentAfterTrailingComma(node, function) : Indent.getNoneIndent();
    }

    boolean containerNormal = ErlangFormattingBlock.isContainerNormal(parentType);
    boolean containerContinuation = ErlangFormattingBlock.isContainerContinuation(parentType, containerNormal);
    if (containerNormal || containerContinuation) {
      boolean initial = elementType == ERL_RADIX;

      boolean left = elementType == ERL_PAR_LEFT || elementType == ERL_CURLY_LEFT ||
        elementType == ERL_BRACKET_LEFT || elementType == ERL_BIN_START || elementType == ERL_RADIX;

      boolean right = elementType == ERL_PAR_RIGHT || elementType == ERL_CURLY_RIGHT ||
        elementType == ERL_BRACKET_RIGHT || elementType == ERL_BIN_END;

      if (initial || left || right &&
        !FormatterUtil.isPrecededBy(node, ERL_COMMA, TokenType.ERROR_ELEMENT) &&
        !FormatterUtil.isPrecededBy(node, ERL_OR_OR, TokenType.ERROR_ELEMENT)) {
        return Indent.getNoneIndent();
      }
      return containerContinuation ? Indent.getContinuationIndent() : Indent.getNormalIndent();
    }

    if ((parentType == ERL_GUARD || parentType == ERL_CLAUSE_GUARD && elementType == ERL_WHEN) && grandfatherType != ERL_IF_CLAUSE) {
      ASTNode clauseGuard = parentType == ERL_GUARD ? grandfather : parent;
      boolean inArgumentList = clauseGuard != null && clauseGuard.getTreeParent() != null &&
                               clauseGuard.getTreeParent().getElementType() == ERL_ARGUMENT_LIST;
      int guardIndentSize = myErlangSettings.GUARD_INDENT_SIZE;
      return guardIndentSize >= 0 && !inArgumentList ? Indent.getSpaceIndent(guardIndentSize) : Indent.getNormalIndent();
    }
    if (parentType == ERL_RECORD_TUPLE) {
      // todo: not a smart solution
      boolean insideCall = PsiTreeUtil.getParentOfType(node.getPsi(), ErlangArgumentDefinition.class, ErlangParenthesizedExpression.class) != null;
      return insideCall ? Indent.getNormalIndent() : Indent.getNoneIndent();
    }
    if (parentType == ERL_BEGIN_END_BODY || parentType == ERL_TRY_EXPRESSIONS_CLAUSE || parentType == ERL_MAYBE_MATCH_EXPRS ) {
      return Indent.getNoneIndent();
    }
    if (parentType == ERL_TRY_CLAUSES || parentType == ERL_FUN_CLAUSES) {
      if (elementType == ERL_SEMI && isPrecededByComma(node)) return getClauseBodyIndent(node, false);
      return Indent.getNormalIndent();
    }
    if (parentType == ERL_CASE_EXPRESSION || parentType == ERL_RECEIVE_EXPRESSION || parentType == ERL_TRY_EXPRESSION ||
        parentType == ERL_BEGIN_END_EXPRESSION || parentType == ERL_IF_EXPRESSION || parentType == ERL_FUN_EXPRESSION || 
        parentType == ERL_CATCH_EXPRESSION || parentType == ERL_MAYBE_EXPRESSION ) {
      if (elementType == ERL_SEMI && isPrecededByComma(node)) {
        return getClauseBodyIndent(node, myErlangSettings.INDENT_RELATIVE);
      }
      if (elementType == ERL_CR_CLAUSE || elementType == ERL_IF_CLAUSE || elementType == ERL_BEGIN_END_BODY ||
        elementType == ERL_TRY_EXPRESSIONS_CLAUSE || elementType == ERL_MAYBE_MATCH_EXPRS || elementType == ERL_AFTER_CLAUSE_BODY) {
        return Indent.getNormalIndent(myErlangSettings.INDENT_RELATIVE);
      }
      if (elementType == ERL_OF || elementType == ERL_CATCH || elementType == ERL_ELSE || elementType == ERL_AFTER || elementType == ERL_END ||
        elementType == ERL_TRY_CLAUSES || elementType == ERL_FUN_CLAUSES) {
        if (elementType == ERL_END) {
          Indent bodyIndent = getIndentOfBodyBeforeEnd(node);
          if (bodyIndent != null) return bodyIndent;
        }
        return myErlangSettings.INDENT_RELATIVE ? Indent.getSpaceIndent(0, true) : Indent.getNoneIndent();
      }
      if (parentType == ERL_CASE_EXPRESSION && elementType != ERL_CASE) {
        return Indent.getNormalIndent(myErlangSettings.INDENT_RELATIVE);
      }
    }
    if (ErlangParserDefinition.COMMENTS.contains(elementType) && (parentType == ERL_TRY_EXPRESSION || parentType == ERL_MAYBE_EXPRESSION)) {
      return Indent.getNormalIndent();
    }
    if (needIndent(parentType)) {
      return Indent.getNormalIndent();
    }
    if (node.getPsi() instanceof ErlangListOpExpression) {
      return Indent.getNoneIndent();
    }
    if (parent.getPsi() instanceof ErlangListOpExpression && (grandfather == null || grandfather.getPsi() instanceof ErlangExpression)) {
      return Indent.getNormalIndent();
    }
    if (parentType == ERL_TOP_TYPE && prevSibling != null) {
      return getTopTypeContinuationIndent(parent);
    }
    if (elementType == ERL_TOP_TYPE && parentType == ERL_TYPE_DEFINITION) {
      return Indent.getNormalIndent();
    }
    if (parentType == ERL_PREFIX_EXPRESSION) {
      return Indent.getNoneIndent();
    }
    if (parent.getPsi() instanceof ErlangExpression && (BIN_OPERATORS.contains(elementType) || BIN_OPERATORS.contains(prevSiblingElementType))) {
      return Indent.getNormalIndent();
    }
    if (parentType == ERL_FUNCTION && (elementType == ERL_DOT || elementType == ERL_SEMI) && isPrecededByComma(node)) {
      return getIndentAfterTrailingComma(node, parent);
    }
    return Indent.getNoneIndent();
  }

  @NotNull
  private Indent getIndentAfterTrailingComma(@NotNull ASTNode node, @NotNull ASTNode function) {
    int indent = myAdjustedRange != null ? getIndentOfExpressionBeforePrecedingComma(node, function, myAdjustedRange) : -1;
    return indent > 0 ? Indent.getSpaceIndent(indent) : Indent.getNormalIndent();
  }

  /**
   * The function before a period at file level that follows a trailing comma of the function, as in
   * {@code setup?PAR,<caret>.} at the end of a file: the parser ends the function at the comma that it cannot continue,
   * and the last period of a file then becomes an error element of the file; {@code null} otherwise.
   */
  @Nullable
  private static ASTNode getFunctionEndingInCommaBeforeFileLevelPeriod(@NotNull ASTNode node) {
    if (node.getElementType() != TokenType.ERROR_ELEMENT || !".".equals(node.getText())) return null;
    PsiElement comma = getPrecedingComma(node);
    PsiElement function = comma != null ? comma.getParent() : null;
    if (function == null || function.getNode().getElementType() != ERL_FUNCTION || function.getLastChild() != comma) return null;
    return function.getNode();
  }

  /**
   * Indent of the body that a trailing comma before {@code end} belongs to, as in {@code a -> ok,<caret>end}
   * while the next expression of a body is being typed; {@code null} if no comma of a body comes before it.
   */
  @Nullable
  private Indent getIndentOfBodyBeforeEnd(@NotNull ASTNode end) {
    PsiElement comma = getPrecedingComma(end);
    ASTNode body = comma != null ? comma.getParent().getNode() : null;
    IElementType bodyType = body != null ? body.getElementType() : null;
    boolean relative = myErlangSettings.INDENT_RELATIVE;
    if (bodyType == ERL_CLAUSE_BODY && body.getTreeParent() != null && startsLine(body.getTreeParent())) {
      // the clause body is indented once from the clause, which is indented once from the expression
      int indentSize = CodeStyle.getIndentOptions(end.getPsi().getContainingFile()).INDENT_SIZE;
      return Indent.getSpaceIndent(2 * indentSize, relative);
    }
    if (bodyType == ERL_CLAUSE_BODY || bodyType == ERL_BEGIN_END_BODY || bodyType == ERL_TRY_EXPRESSIONS_CLAUSE ||
        bodyType == ERL_MAYBE_MATCH_EXPRS) {
      return Indent.getNormalIndent(relative);
    }
    return null;
  }

  /**
   * Whether the code before the node ends with a comma, as in {@code ok,<caret>.} while the next expression
   * of a clause body is being typed.
   */
  private static boolean isPrecededByComma(@NotNull ASTNode node) {
    return getPrecedingComma(node) != null;
  }

  @Nullable
  private static PsiElement getPrecedingComma(@NotNull ASTNode node) {
    PsiElement prevLeaf = PsiTreeUtil.prevVisibleLeaf(node.getPsi());
    while (prevLeaf instanceof PsiComment) {
      prevLeaf = PsiTreeUtil.prevVisibleLeaf(prevLeaf);
    }
    return prevLeaf != null && prevLeaf.getNode().getElementType() == ERL_COMMA ? prevLeaf : null;
  }

  /**
   * The column of the expression before the comma that the node follows, as {@code ok} in {@code ok,<caret>.}, relative
   * to the indent of the line where the function starts, when the expression starts a line, or -1. A case, begin or try
   * before the node may still be open, so the column of the innermost body that holds the comma is measured instead of
   * derived from the function. It is measured only when the indent of a line is adjusted, as on Enter: Reformat Code
   * moves the expression too, so its column before the reformat is not where it ends up. For the same reason it is not
   * measured when the line of the expression is in the adjusted range as well.
   */
  private int getIndentOfExpressionBeforePrecedingComma(@NotNull ASTNode node, @NotNull ASTNode function, @NotNull TextRange adjustedRange) {
    PsiElement comma = getPrecedingComma(node);
    PsiElement expression = comma != null ? PsiTreeUtil.skipWhitespacesAndCommentsBackward(comma) : null;
    if (expression instanceof ErlangFunctionClause clause && clause.getClauseBody() != null) {
      // the parser ends the clause before a comma that it cannot continue, as after setup?PAR of a fragment macro
      expression = ContainerUtil.getLastItem(clause.getClauseBody().getExpressionList());
    }
    if (!(expression instanceof ErlangExpression) || !startsLine(expression.getNode())) return -1;
    CharSequence text = expression.getContainingFile().getNode().getChars();
    int expressionStart = expression.getTextRange().getStartOffset();
    if (adjustedRange.getStartOffset() <= expressionStart && adjustedRange.getEndOffset() >= getLineStart(text, expressionStart)) return -1;
    return getColumn(text, expressionStart) - getLineIndent(text, function.getStartOffset());
  }

  private int getLineIndent(@NotNull CharSequence text, int offset) {
    int lineStart = getLineStart(text, offset);
    int indentEnd = lineStart;
    while (indentEnd < offset && (text.charAt(indentEnd) == ' ' || text.charAt(indentEnd) == '\t')) indentEnd++;
    return getColumn(text, indentEnd);
  }

  private int getColumn(@NotNull CharSequence text, int offset) {
    int column = 0;
    for (int i = getLineStart(text, offset); i < offset; i++) {
      column = text.charAt(i) == '\t' ? (column / myTabSize + 1) * myTabSize : column + 1;
    }
    return column;
  }

  private static int getLineStart(@NotNull CharSequence text, int offset) {
    int lineStart = offset;
    while (lineStart > 0 && text.charAt(lineStart - 1) != '\n') lineStart--;
    return lineStart;
  }

  /**
   * Indent of a semicolon between clauses that follows a trailing comma, as in {@code a -> ok,<caret>;}: the clause
   * body. It is one level deeper than the clause when the clause starts a line, and one level inside the block
   * when the clause starts on the line of the block keyword, as in {@code case X of a -> ok,<caret>;}.
   */
  @NotNull
  private static Indent getClauseBodyIndent(@NotNull ASTNode node, boolean relativeToDirectParent) {
    ASTNode clause = FormatterUtil.getPreviousNonWhitespaceSibling(node);
    while (clause != null && ErlangParserDefinition.COMMENTS.contains(clause.getElementType())) {
      clause = FormatterUtil.getPreviousNonWhitespaceSibling(clause);
    }
    if (clause == null || !startsLine(clause)) return Indent.getNormalIndent(relativeToDirectParent);
    int indentSize = CodeStyle.getIndentOptions(node.getPsi().getContainingFile()).INDENT_SIZE;
    return Indent.getSpaceIndent(2 * indentSize, relativeToDirectParent);
  }

  /**
   * Indent of the lines of a multi-line type union after its first member. The indent is relative to the line
   * where the union starts: if the union, or the list item that holds it, starts a line, the union lines are
   * aligned with it; otherwise they get the indent the item itself would get on a new line.
   */
  @NotNull
  private Indent getTopTypeContinuationIndent(@NotNull ASTNode topType) {
    ASTNode item = topType;
    ASTNode container = item.getTreeParent();
    while (true) {
      if (startsLine(item) || isForcedToNewLine(item)) return Indent.getNoneIndent();
      if (container == null || isTopTypeContainer(container.getElementType())) break;
      item = container;
      container = item.getTreeParent();
    }
    IElementType containerType = container != null ? container.getElementType() : null;
    boolean containerNormal = ErlangFormattingBlock.isContainerNormal(containerType);
    boolean containerContinuation = ErlangFormattingBlock.isContainerContinuation(containerType, containerNormal);
    return containerContinuation ? Indent.getContinuationIndent() : Indent.getNormalIndent();
  }

  /**
   * Whether the formatter itself moves the node to a new line, which {@link #startsLine} does not see yet.
   */
  private boolean isForcedToNewLine(@NotNull ASTNode node) {
    if (myErlangSettings.NEW_LINE_AFTER_ARROW == ErlangCodeStyleSettings.NewLineAfterArrow.DO_NOT_FORCE) return false;
    ASTNode prevLeaf = FormatterUtil.getPreviousNonWhitespaceLeaf(node);
    return prevLeaf != null && prevLeaf.getElementType() == ERL_ARROW;
  }

  static boolean isTopTypeContainer(@NotNull IElementType type) {
    return type == ERL_TYPE_DEFINITION || needIndent(type) ||
      ErlangFormattingBlock.isContainerNormal(type) || ErlangFormattingBlock.isContainerContinuation(type, false);
  }

  static boolean startsLine(@NotNull ASTNode node) {
    PsiElement prevLeaf = PsiTreeUtil.prevLeaf(node.getPsi());
    return prevLeaf == null || prevLeaf instanceof PsiWhiteSpace && prevLeaf.textContains('\n');
  }

  private static boolean needIndent(@Nullable IElementType type) {
    return ErlangFormattingBlock.BLOCKS_TOKEN_SET.contains(type);
  }
}
