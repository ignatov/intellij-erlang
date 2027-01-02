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

import com.intellij.formatting.*;
import com.intellij.formatting.alignment.AlignmentStrategy;
import com.intellij.lang.ASTNode;
import com.intellij.openapi.util.Ref;
import com.intellij.openapi.util.TextRange;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.psi.PsiElement;
import com.intellij.psi.TokenType;
import com.intellij.psi.codeStyle.CommonCodeStyleSettings;
import com.intellij.psi.formatter.FormatterUtil;
import com.intellij.psi.formatter.WrappingUtil;
import com.intellij.psi.formatter.common.AbstractBlock;
import com.intellij.psi.impl.source.tree.LeafPsiElement;
import com.intellij.psi.impl.source.tree.TreeUtil;
import com.intellij.psi.tree.IElementType;
import com.intellij.psi.tree.TokenSet;
import com.intellij.psi.util.PsiTreeUtil;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.ErlangLanguage;
import org.intellij.erlang.formatter.settings.ErlangCodeStyleSettings;
import org.intellij.erlang.parser.ErlangLexer;
import org.intellij.erlang.psi.*;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

import static org.intellij.erlang.ErlangParserDefinition.COMMENTS;
import static org.intellij.erlang.ErlangTypes.*;

public class ErlangFormattingBlock extends AbstractBlock {
  public static final TokenSet BLOCKS_TOKEN_SET = TokenSet.create(
    ERL_CLAUSE_BODY,
    ERL_MACROS_BODY,
    ERL_TUPLE_EXPRESSION,
    ERL_LIST_EXPRESSION,
    ERL_TRY_CLAUSES,
    ERL_CATCH_EXPRESSION,
    ERL_BEGIN_END_BODY,
    ERL_TOP_TYPE_CLAUSE,
    ERL_FUN_CLAUSES,
    ERL_TRY_EXPRESSIONS_CLAUSE,
    ERL_MAYBE_MATCH_EXPRS,
    ERL_TYPE_SIG_GUARD,
    ERL_TOP_TYPE_CLAUSE
  );
  private static final TokenSet CURLY_CONTAINERS = TokenSet.create(
    ERL_TUPLE_EXPRESSION, ERL_RECORD_TUPLE, ERL_TYPED_RECORD_FIELDS, ERL_RECORD_LIKE_TYPE, ERL_MAP_TUPLE
  );
  private static final TokenSet PARENTHESIS_CONTAINERS = TokenSet.create(
    ERL_PARENTHESIZED_EXPRESSION, ERL_ARGUMENT_LIST, ERL_ARGUMENT_DEFINITION_LIST, ERL_FUN_TYPE, ERL_FUN_TYPE_ARGUMENTS
  );
  private static final TokenSet BRACKETS_CONTAINERS = TokenSet.create(
    ERL_LIST_EXPRESSION, ERL_EXPORT_FUNCTIONS, ERL_EXPORT_TYPES, ERL_BINARY_EXPRESSION
  );
  private static final TokenSet SPACED_KEYWORDS = TokenSet.create(
    ERL_AFTER, ERL_WHEN, ERL_BEGIN, ERL_END, ERL_OF, ERL_CASE, ERL_CATCH, ERL_ELSE, ERL_IF, ERL_RECEIVE,
    ERL_TRY, ERL_MAYBE, ERL_DIV, ERL_REM, ERL_OR, ERL_XOR, ERL_BOR, ERL_BXOR, ERL_BSL, ERL_BSR, ERL_AND, ERL_BAND);
  private static final TokenSet BINARY_EXPRESSIONS = TokenSet.create(
    ERL_LIST_OP_EXPRESSION, ERL_ASSIGNMENT_EXPRESSION, ERL_SEND_EXPRESSION, //right-assoc
    ERL_ADDITIVE_EXPRESSION, ERL_MULTIPLICATIVE_EXPRESSION
  );
  private static final TokenSet SPACED_OPERATORS = TokenSet.create(
    ERL_OP_PLUS, ERL_OP_MINUS, ERL_OP_PLUS_PLUS, ERL_OP_MINUS_MINUS, ERL_OP_AR_MUL, ERL_OP_AR_DIV,
    ERL_OP_EQ_EQ, ERL_OP_DIV_EQ, ERL_OP_EQ_COL_EQ, ERL_OP_EQ_DIV_EQ, ERL_OP_LT, ERL_OP_EQ_LT, ERL_OP_GT, ERL_OP_GT_EQ,
    ERL_OR_OR, ERL_OP_OR, ERL_OP_EQ, ERL_OP_LT_MINUS, ERL_OP_LT_COLON_MINUS, ERL_OP_LT_COLON_EQ, ERL_OP_EXL,
    ERL_ASSOC, ERL_MATCH
  );

  private final Indent myIndent;
  private final AlignmentStrategy myAlignmentStrategy;
  private final CommonCodeStyleSettings mySettings;
  private final ErlangCodeStyleSettings myErlangSettings;
  private final SpacingBuilder mySpacingBuilder;
  @Nullable private final TextRange myAdjustedRange;
  private List<Block> mySubBlocks;
  @Nullable private Alignment myItemAlignment;

  public ErlangFormattingBlock(@NotNull ASTNode node,
                               @Nullable Alignment alignment,
                               @Nullable AlignmentStrategy alignmentStrategy,
                               @Nullable Wrap wrap,
                               @NotNull CommonCodeStyleSettings settings,
                               @NotNull ErlangCodeStyleSettings erlangSettings,
                               @NotNull SpacingBuilder spacingBuilder,
                               int binaryExpressionIndex,
                               @Nullable TextRange adjustedRange) {
    super(node, wrap, alignment);
    myAlignmentStrategy = alignmentStrategy;
    mySettings = settings;
    myErlangSettings = erlangSettings;
    mySpacingBuilder = spacingBuilder;
    myAdjustedRange = adjustedRange;
    CommonCodeStyleSettings.IndentOptions indentOptions = settings.getIndentOptions();
    int tabSize = (indentOptions != null ? indentOptions : CommonCodeStyleSettings.IndentOptions.DEFAULT_INDENT_OPTIONS).TAB_SIZE;
    myIndent = new ErlangIndentProcessor(erlangSettings, tabSize, adjustedRange).getChildIndent(node, binaryExpressionIndex);
  }

  @Override
  public Indent getIndent() {
    return myIndent;
  }

  @NotNull
  @Override
  protected List<Block> buildChildren() {
    if (mySubBlocks == null) {
      mySubBlocks = buildSubBlocks();
    }
    return new ArrayList<>(mySubBlocks);
  }

  private List<Block> buildSubBlocks() {
    final List<Block> blocks = new ArrayList<>();
    final Alignment baseAlignment = Alignment.createAlignment(!(myNode.getPsi() instanceof ErlangFakeBinaryExpression));
    final Alignment baseAlignment2 = Alignment.createAlignment();
    final AlignmentStrategy alignmentStrategy = createOrGetAlignmentStrategy();
    final Ref<Wrap> chopDownIfLongWrap = new Ref<>();

    // if uniform binary expressions option is enabled, blocks for binary expression sequences are built flat, that is
    // for an expression like 1 + 1 + 1 a single parent block with 5 children in it is constructed.
    if (myErlangSettings.UNIFORM_BINARY_EXPRESSIONS && BINARY_EXPRESSIONS.contains(myNode.getElementType())) {
      class BinaryExpressionSequenceBlocksBuilder {
        private int myBinaryExpressionIndex = 0;
        private void build(ASTNode node) {
          for (ASTNode child = node.getFirstChildNode(); child != null; child = child.getTreeNext()) {
            if (!shouldCreateBlockFor(child)) continue;
            IElementType childType = child.getElementType();
            if (BINARY_EXPRESSIONS.contains(childType) ||
              myBinaryExpressionIndex != 0 &&
                childType == ERL_MAX_EXPRESSION &&
                child.getFirstChildNode() != null &&
                child.getFirstChildNode().getElementType() == ERL_STRING_LITERAL) {
              build(child);
            }
            else {
              blocks.add(createChildBlock(node, child, chopDownIfLongWrap, baseAlignment, baseAlignment2, alignmentStrategy, myBinaryExpressionIndex));
              myBinaryExpressionIndex++;
            }
          }
        }
      }
      new BinaryExpressionSequenceBlocksBuilder().build(myNode);
    }
    else {
      ASTNode funHeadEnd = getFunHeadEnd();
      List<Block> funHead = funHeadEnd != null ? new ArrayList<>() : null;
      for (ASTNode child = myNode.getFirstChildNode(); child != null; child = child.getTreeNext()) {
        if (!shouldCreateBlockFor(child)) continue;
        Block block = createChildBlock(myNode, child, chopDownIfLongWrap, baseAlignment, baseAlignment2, alignmentStrategy, -1);
        if (funHead == null) {
          blocks.add(block);
          continue;
        }
        funHead.add(block);
        if (child == funHeadEnd) {
          blocks.add(new FunHeadBlock(funHead));
          funHead = null;
        }
      }
    }
    return Collections.unmodifiableList(blocks);
  }

  /**
   * With relative indents, the body of a fun clause that starts on the line of {@code fun} is indented relative to
   * {@code fun}, as {@code end} is. The platform only anchors a child on a new line to the column of its direct parent,
   * so {@code fun} and the clauses are grouped in a {@link FunHeadBlock} that starts at {@code fun}.
   */
  @Nullable
  private ASTNode getFunHeadEnd() {
    if (!myErlangSettings.INDENT_RELATIVE || myNode.getElementType() != ERL_FUN_EXPRESSION) return null;
    ASTNode clauses = myNode.findChildByType(ERL_FUN_CLAUSES);
    if (clauses == null || clauses.getTextLength() == 0) return null;
    int funStart = myNode.getStartOffset();
    CharSequence beforeClauses = myNode.getChars().subSequence(0, clauses.getStartOffset() - funStart);
    return StringUtil.containsLineBreak(beforeClauses) ? null : clauses;
  }

  /**
   * Its enforced indent and alignment make the platform compute the offset of its children's lines from the column
   * of the enclosing fun expression instead of the start of the line.
   */
  private class FunHeadBlock implements Block {
    private final List<Block> mySubBlocks;
    private final Alignment myAlignment = Alignment.createAlignment();

    private FunHeadBlock(@NotNull List<Block> subBlocks) {
      mySubBlocks = Collections.unmodifiableList(subBlocks);
    }

    @NotNull
    @Override
    public TextRange getTextRange() {
      return TextRange.create(mySubBlocks.getFirst().getTextRange().getStartOffset(),
                              mySubBlocks.getLast().getTextRange().getEndOffset());
    }

    @NotNull
    @Override
    public List<Block> getSubBlocks() {
      return mySubBlocks;
    }

    @Nullable
    @Override
    public Wrap getWrap() {
      return null;
    }

    @NotNull
    @Override
    public Indent getIndent() {
      return Indent.getIndent(Indent.Type.NONE, false, true);
    }

    @NotNull
    @Override
    public Alignment getAlignment() {
      return myAlignment;
    }

    @Nullable
    @Override
    public Spacing getSpacing(@Nullable Block child1, @NotNull Block child2) {
      return ErlangFormattingBlock.this.getSpacing(child1, child2);
    }

    @NotNull
    @Override
    public ChildAttributes getChildAttributes(int newChildIndex) {
      return getFlatChildAttributes(newChildIndex);
    }

    @Override
    public boolean isIncomplete() {
      return mySubBlocks.getLast().isIncomplete();
    }

    @Override
    public boolean isLeaf() {
      return false;
    }
  }

  private static boolean shouldCreateBlockFor(ASTNode node) {
    return node.getTextRange().getLength() != 0 && node.getElementType() != TokenType.WHITE_SPACE;
  }

  private ErlangFormattingBlock createChildBlock(ASTNode parent,
                                                 ASTNode child,
                                                 Ref<Wrap> chopDownIfLongWrap,
                                                 Alignment baseAlignment,
                                                 Alignment baseAlignment2,
                                                 @Nullable AlignmentStrategy alignmentStrategy,
                                                 int binaryExpressionIndex) {
    Alignment alignment = getAlignment(parent, child, baseAlignment, baseAlignment2, binaryExpressionIndex);
    WrapType wrapType = calculateWrapType(parent, child);
    Wrap wrap;
    if (wrapType == WrapType.CHOP_DOWN_IF_LONG) {
      if (chopDownIfLongWrap.isNull()) {
        chopDownIfLongWrap.set(Wrap.createWrap(wrapType, true));
      }
      wrap = chopDownIfLongWrap.get();
    }
    else if (wrapType == null) {
      wrap = null;
    }
    else {
      wrap = Wrap.createWrap(wrapType, true);
    }
    ErlangFormattingBlock block =
      new ErlangFormattingBlock(child, alignment, alignmentStrategy, wrap, mySettings, myErlangSettings, mySpacingBuilder, binaryExpressionIndex, myAdjustedRange);
    block.myItemAlignment = ErlangIndentProcessor.isTopTypeContainer(parent.getElementType()) ? alignment : myItemAlignment;
    return block;
  }

  @Nullable
  private WrapType calculateWrapType(@NotNull ASTNode parent, @NotNull ASTNode node) {
    IElementType parentType = parent.getElementType();
    PsiElement nodePsi = node.getPsi();
    PsiElement parentPsi = parent.getPsi();
    if (parentType == ERL_CLAUSE_BODY && nodePsi instanceof ErlangExpression) {
      if (parent == myNode && isAlignedFunctionClauseBody()) return null;
      return WrappingUtil.getWrapType(myErlangSettings.EXPRESSION_IN_CLAUSE_WRAP);
    }
    if (parentType == ERL_ARGUMENT_LIST && nodePsi instanceof ErlangExpression) {
      return WrappingUtil.getWrapType(mySettings.CALL_PARAMETERS_WRAP);
    }
    if (parentType == ERL_ARGUMENT_DEFINITION_LIST) {
      if (!areFunctionParametersWrapped(parent)) return null;
      boolean wrapped = myErlangSettings.NEW_LINE_BEFORE_COMMA ? node.getElementType() == ERL_COMMA : nodePsi instanceof ErlangArgumentDefinition;
      // a fun head broken right after "fun(" pushes the aligned blocks around the fun far to the right
      if (wrapped && myErlangSettings.ALIGN_MULTILINE_BLOCK && parentPsi.getParent() instanceof ErlangFunClause &&
        PsiTreeUtil.getPrevSiblingOfType(nodePsi, ErlangArgumentDefinition.class) == null) {
        return null;
      }
      return wrapped ? WrappingUtil.getWrapType(mySettings.METHOD_PARAMETERS_WRAP) : null;
    }
    if (parentPsi instanceof ErlangFakeBinaryExpression && nodePsi instanceof ErlangExpression) {
      return WrappingUtil.getWrapType(mySettings.BINARY_OPERATION_WRAP);
    }
    return null;
  }

  private boolean areFunctionParametersWrapped(@NotNull ASTNode argumentDefinitionList) {
    if (mySettings.METHOD_PARAMETERS_WRAP == CommonCodeStyleSettings.DO_NOT_WRAP) return false;
    if (!(argumentDefinitionList.getPsi().getParent() instanceof ErlangFunClause)) return true;
    // aligned fun clauses would anchor wrapped parameters to the clause column,
    // and aligned commas of a wrapped comma-first fun head cannot be aligned ("Can't align block")
    return !myErlangSettings.ALIGN_FUN_CLAUSES &&
      !(myErlangSettings.NEW_LINE_BEFORE_COMMA && myErlangSettings.ALIGN_MULTILINE_BLOCK);
  }

  @Nullable
  private Alignment getAlignment(@NotNull ASTNode parent, @NotNull ASTNode child, @Nullable Alignment baseAlignment, @Nullable Alignment baseAlignment2, int binaryExpressionIndex) {
    IElementType childType = child.getElementType();
    IElementType parentType = parent.getElementType();
    Alignment fromStrategy = calculateAlignmentFromStrategy(parent, child);
    if (fromStrategy != null) return fromStrategy;

    if (PARENTHESIS_CONTAINERS.contains(parentType)) {
      if (childType != ERL_PAR_LEFT && childType != ERL_PAR_RIGHT && childType != ERL_COMMA) {if (myErlangSettings.ALIGN_MULTILINE_BLOCK) return baseAlignment;}
      else if (myErlangSettings.NEW_LINE_BEFORE_COMMA) return baseAlignment2;
    }
    if (CURLY_CONTAINERS.contains(parentType)) {
      if (childType != ERL_CURLY_LEFT && childType != ERL_CURLY_RIGHT && childType != ERL_COMMA && childType != ERL_RADIX) {
        if (myErlangSettings.ALIGN_MULTILINE_BLOCK) return baseAlignment;
      }
      else if (myErlangSettings.NEW_LINE_BEFORE_COMMA) return baseAlignment2;
    }
    if (BRACKETS_CONTAINERS.contains(parentType)) {
      if ((childType == ERL_BRACKET_RIGHT || childType == ERL_BIN_END) && myErlangSettings.ALIGN_MULTILINE_BLOCK &&
        FormatterUtil.isPrecededBy(child, ERL_COMMA, TokenType.ERROR_ELEMENT)) {
        return baseAlignment; // the closing bracket takes the place of the element that is being typed after the comma
      }
      if (childType != ERL_BRACKET_LEFT && childType != ERL_BRACKET_RIGHT && childType != ERL_BIN_START && childType != ERL_BIN_END &&
        childType != ERL_COMMA && childType != ERL_OP_OR) {if (myErlangSettings.ALIGN_MULTILINE_BLOCK) return baseAlignment;}
      else if (myErlangSettings.NEW_LINE_BEFORE_COMMA) return baseAlignment2;
    }
    if (myErlangSettings.ALIGN_MULTILINE_BLOCK) {
      if (parentType == ERL_LIST_COMPREHENSION) {
        boolean bracketsCurliesOrComma = childType == ERL_BRACKET_LEFT || childType == ERL_BRACKET_RIGHT || childType == ERL_COMMA ||
          childType == ERL_CURLY_LEFT || childType == ERL_CURLY_RIGHT || childType == ERL_RADIX;
        if (!bracketsCurliesOrComma && childType != ERL_BIN_START && childType != ERL_BIN_END && childType != ERL_LC_EXPRESSION) return baseAlignment;
      }
      if (parentType == ERL_FUN_TYPE_SIGS && childType == ERL_TYPE_SIG) {
        return baseAlignment;
      }
      PsiElement psi = parent.getPsi();
      if ((psi instanceof ErlangFakeBinaryExpression || parentType == ERL_MAX_EXPRESSION && childType == ERL_STRING_LITERAL) &&
        (binaryExpressionIndex > 1 || binaryExpressionIndex < 0)) {
        return baseAlignment;
      }
    }
    if (myErlangSettings.ALIGN_GUARDS && parentType == ERL_GUARD && childType != ERL_COMMA) return baseAlignment;
    if (parentType == ERL_CLAUSE_BODY && isLastExpressionOfRecoveredBody(parent, child)) return Alignment.createAlignment();
    if (myErlangSettings.ALIGN_MULTILINE_BLOCK && parentType == ERL_TOP_TYPE && child != parent.getFirstChildNode() &&
        ErlangIndentProcessor.startsLine(child)) {
      // the lines of a type union are aligned with the aligned element that holds the union
      return myItemAlignment;
    }
    return null;
  }

  /**
   * The last expression of a clause body that the parser's recovery cut short gets an alignment of its own, which
   * {@link #getRecoveredBodyAlignment} gives to a new line after the comma that the enclosing body took.
   */
  private static boolean isLastExpressionOfRecoveredBody(@NotNull ASTNode clauseBody, @NotNull ASTNode child) {
    return child.getPsi() instanceof ErlangExpression && FormatterUtil.isIncomplete(clauseBody) &&
      PsiTreeUtil.getNextSiblingOfType(child.getPsi(), ErlangExpression.class) == null;
  }

  @Nullable
  private Alignment calculateAlignmentFromStrategy(@NotNull ASTNode parent, ASTNode child) {
    @NotNull IElementType childType = child.getElementType();
    @NotNull IElementType parentType = parent.getElementType();
    if (myAlignmentStrategy != null) {
      Alignment alignment = myAlignmentStrategy.getAlignment(parentType, childType);
      if (alignment != null &&
        childType == ERL_CLAUSE_BODY && myErlangSettings.ALIGN_FUNCTION_CLAUSES &&
        (myErlangSettings.NEW_LINE_AFTER_ARROW == ErlangCodeStyleSettings.NewLineAfterArrow.FORCE || StringUtil.countNewLines(child.getText()) > 0 ||
          myErlangSettings.EXPRESSION_IN_CLAUSE_WRAP == CommonCodeStyleSettings.WRAP_ALWAYS ||
          myErlangSettings.EXPRESSION_IN_CLAUSE_WRAP != CommonCodeStyleSettings.DO_NOT_WRAP &&
            oneLineLength(parent, child) > mySettings.getRootSettings().getRightMargin(ErlangLanguage.INSTANCE))) {
        // a body that this run makes multi-line is not aligned, as the next run would not align it
        return null; // redesign this hack
      }
      return alignment;
    }
    return null;
  }

  /**
   * Whether the expressions of this block are those of a function clause body that is aligned with the other clauses.
   * They are not wrapped at the right margin: the wrapped body would leave the alignment on the next run.
   */
  private boolean isAlignedFunctionClauseBody() {
    return myErlangSettings.ALIGN_FUNCTION_CLAUSES && getAlignment() != null && myNode.getElementType() == ERL_CLAUSE_BODY &&
      myNode.getTreeParent() != null && myNode.getTreeParent().getElementType() == ERL_FUNCTION_CLAUSE;
  }

  /**
   * The length of the last line of the clause when its body is on that line, with its ';' or '.'. A line break in the
   * head is kept, so the line starts after the last one, at the indent of the parameters. The length is computed from
   * the tokens and the spaces the formatter puts between them, not from the whitespace of the input, so a reformatted
   * clause gives the same length as the clause before the reformat.
   */
  private int oneLineLength(@NotNull ASTNode clause, @NotNull ASTNode body) {
    ASTNode first = TreeUtil.findFirstLeaf(clause);
    int length = 1;
    for (ASTNode leaf = first; leaf != null && leaf.getStartOffset() < body.getStartOffset(); leaf = TreeUtil.nextLeaf(leaf)) {
      if (StringUtil.containsLineBreak(leaf.getChars())) {
        first = TreeUtil.nextLeaf(leaf);
        length = 1 + mySettings.getRootSettings().getIndentOptions(ErlangFileType.MODULE).CONTINUATION_INDENT_SIZE;
      }
    }
    int end = clause.getTextRange().getEndOffset();
    ASTNode prev = null;
    for (ASTNode leaf = first; leaf != null && leaf.getStartOffset() < end; leaf = TreeUtil.nextLeaf(leaf)) {
      if (StringUtil.isEmptyOrSpaces(leaf.getChars())) continue;
      if (prev != null) length += spacesBetween(prev, leaf);
      length += leaf.getTextLength();
      prev = leaf;
    }
    return length;
  }

  /**
   * The spaces that the rules of {@link ErlangFormattingModelBuilder} put between two tokens on one line.
   */
  private int spacesBetween(@NotNull ASTNode prev, @NotNull ASTNode next) {
    IElementType prevType = prev.getElementType();
    IElementType nextType = next.getElementType();
    if (nextType == ERL_COMMA) return mySettings.SPACE_BEFORE_COMMA ? 1 : 0;
    if (prevType == ERL_COMMA) return mySettings.SPACE_AFTER_COMMA ? 1 : 0;
    if (nextType == ERL_SEMI) return 0;
    Boolean space = spaceAround(prev);
    if (space == null) space = spaceAround(next);
    if (space != null) return space ? 1 : 0;
    if (prevType == ERL_BRACKET_LEFT || prevType == ERL_CURLY_LEFT || prevType == ERL_BIN_START || prevType == ERL_PAR_LEFT ||
      nextType == ERL_BRACKET_RIGHT || nextType == ERL_CURLY_RIGHT || nextType == ERL_BIN_END || nextType == ERL_PAR_RIGHT ||
      nextType == ERL_PAR_LEFT) {
      return 0;
    }
    if (SPACED_KEYWORDS.contains(prevType) || SPACED_KEYWORDS.contains(nextType)) return 1;
    return isWordChar(prev.getChars().charAt(prev.getTextLength() - 1)) && isWordChar(next.getChars().charAt(0)) ? 1 : 0;
  }

  /**
   * Whether the formatter puts spaces around an operator, or null if the token is not such an operator.
   */
  @Nullable
  private Boolean spaceAround(@NotNull ASTNode leaf) {
    IElementType type = leaf.getElementType();
    IElementType parentType = leaf.getTreeParent() != null ? leaf.getTreeParent().getElementType() : null;
    if (type == ERL_ARROW || type == ERL_ASSOC || type == ERL_MATCH) return myErlangSettings.SPACE_AROUND_ARROW;
    if (type == ERL_OP_EQ) {
      return parentType == ERL_RECORD_FIELD || parentType == ERL_TYPED_EXPR ? myErlangSettings.SPACE_AROUND_EQ_IN_RECORDS
                                                                           : mySettings.SPACE_AROUND_ASSIGNMENT_OPERATORS;
    }
    if (type == ERL_OP_LT_MINUS) return myErlangSettings.SPACE_AROUND_LEFT_ARROW;
    if (type == ERL_OP_EXL) return myErlangSettings.SPACE_AROUND_SEND;
    if (type == ERL_OP_PLUS || type == ERL_OP_PLUS_PLUS || type == ERL_OP_MINUS && parentType == ERL_ADDITIVE_EXPRESSION) {
      return mySettings.SPACE_AROUND_ADDITIVE_OPERATORS;
    }
    if (type == ERL_OP_AR_MUL || type == ERL_OP_AR_DIV && parentType == ERL_MULTIPLICATIVE_EXPRESSION) {
      return mySettings.SPACE_AROUND_MULTIPLICATIVE_OPERATORS;
    }
    if (type == ERL_OP_EQ_EQ || type == ERL_OP_DIV_EQ || type == ERL_OP_EQ_DIV_EQ || type == ERL_OP_EQ_COL_EQ) {
      return mySettings.SPACE_AROUND_EQUALITY_OPERATORS;
    }
    if (type == ERL_OP_OR && parentType == ERL_LIST_EXPRESSION) return myErlangSettings.SPACE_AROUND_OR_IN_LISTS;
    if (type == ERL_OP_LT || type == ERL_OP_EQ_LT || type == ERL_OP_GT || type == ERL_OP_GT_EQ ||
      type == ERL_OR_OR || type == ERL_OR || type == ERL_ANDALSO || type == ERL_ORELSE) {
      return mySettings.SPACE_AROUND_LOGICAL_OPERATORS;
    }
    return null;
  }

  private static boolean isWordChar(char c) {
    return Character.isLetterOrDigit(c) || c == '_';
  }

  @Nullable
  private AlignmentStrategy createOrGetAlignmentStrategy() {
    PsiElement psi = getNode().getPsi();
    if (myErlangSettings.ALIGN_FUNCTION_CLAUSES && psi instanceof ErlangFunction) {
      return AlignmentStrategy.createAlignmentPerTypeStrategy(Collections.singletonList(ERL_CLAUSE_BODY), ERL_FUNCTION_CLAUSE, true);
    }
    if (myErlangSettings.ALIGN_FUN_CLAUSES && psi instanceof ErlangFunExpression) {
      return AlignmentStrategy.createAlignmentPerTypeStrategy(Collections.singletonList(ERL_FUN_CLAUSE), ERL_FUN_CLAUSES, true);
    }
    if (myErlangSettings.ALIGN_RECORD_FIELD_ASSIGNMENTS && psi instanceof ErlangRecordTuple) {
      return AlignmentStrategy.createAlignmentPerTypeStrategy(Collections.singletonList(ERL_OP_EQ), ERL_RECORD_FIELD, true);
    }

    return myAlignmentStrategy;
  }

  @Override
  @Nullable
  public Spacing getSpacing(@Nullable Block child1, @NotNull Block child2) {
    if (child1 instanceof FunHeadBlock) {
      child1 = child1.getSubBlocks().getLast();
    }
    if (child2 instanceof ErlangFormattingBlock) {
      ASTNode node = ((ErlangFormattingBlock) child2).getNode();
      if (COMMENTS.contains(node.getElementType()) && mySettings.KEEP_FIRST_COLUMN_COMMENT) {
        return Spacing.createKeepingFirstColumnSpacing(0, Integer.MAX_VALUE, true, mySettings.KEEP_BLANK_LINES_IN_CODE);
      }
    }
    //adds a space between fun and and fun name var in named fun expressions
    if (child1 instanceof ErlangFormattingBlock && child2 instanceof ErlangFormattingBlock &&
      ((ErlangFormattingBlock) child1).getNode().getElementType() == ERL_FUN &&
      ((ErlangFormattingBlock) child2).getNode().getElementType() == ERL_FUN_CLAUSES) {
      ErlangFunClauses funClauses = (ErlangFunClauses) ((ErlangFormattingBlock) child2).getNode().getPsi();
      List<ErlangFunClause> funClauseList = funClauses.getFunClauseList();
      if (!funClauseList.isEmpty() && funClauseList.getFirst().getArgumentDefinition() != null) {
        return Spacing.createSpacing(1, 1, 0, mySettings.KEEP_LINE_BREAKS, mySettings.KEEP_BLANK_LINES_IN_CODE);
      }
    }
    //force newline after arrow
    if (myErlangSettings.NEW_LINE_AFTER_ARROW != ErlangCodeStyleSettings.NewLineAfterArrow.DO_NOT_FORCE &&
      child1 instanceof ErlangFormattingBlock && ((ErlangFormattingBlock) child1).getNode().getElementType() == ERL_ARROW) {
      int spaceAroundArrow = myErlangSettings.SPACE_AROUND_ARROW ? 1 : 0;
      if (myErlangSettings.NEW_LINE_AFTER_ARROW == ErlangCodeStyleSettings.NewLineAfterArrow.FORCE_EXCEPT_ONE_LINE_CLAUSES) {
        TextRange dependency = TextRange.create(child2.getTextRange().getStartOffset(), this.getTextRange().getEndOffset());
        return Spacing.createDependentLFSpacing(spaceAroundArrow, spaceAroundArrow, dependency, mySettings.KEEP_LINE_BREAKS, mySettings.KEEP_BLANK_LINES_IN_CODE);
      }
      return Spacing.createSpacing(spaceAroundArrow, spaceAroundArrow, 1, mySettings.KEEP_LINE_BREAKS, mySettings.KEEP_BLANK_LINES_IN_CODE);
    }
    //comma first function parameters are wrapped before the commas, so a line break after a comma is not kept
    if (myErlangSettings.NEW_LINE_BEFORE_COMMA && myNode.getElementType() == ERL_ARGUMENT_DEFINITION_LIST &&
      areFunctionParametersWrapped(myNode) &&
      child1 instanceof ErlangFormattingBlock && ((ErlangFormattingBlock) child1).getNode().getElementType() == ERL_COMMA &&
      child2 instanceof ErlangFormattingBlock && ((ErlangFormattingBlock) child2).getNode().getPsi() instanceof ErlangArgumentDefinition) {
      int spaceAfterComma = mySettings.SPACE_AFTER_COMMA ? 1 : 0;
      return Spacing.createSpacing(spaceAfterComma, spaceAfterComma, 0, false, 0);
    }
    //an operator written next to its operand must not form another token, as A--B or X<-1 would
    if (child1 instanceof ErlangFormattingBlock && child2 instanceof ErlangFormattingBlock &&
      operatorWouldMerge(((ErlangFormattingBlock) child1).getNode(), ((ErlangFormattingBlock) child2).getNode())) {
      return Spacing.createSpacing(1, 1, 0, mySettings.KEEP_LINE_BREAKS, mySettings.KEEP_BLANK_LINES_IN_CODE);
    }
    //blocks of nested binary expressions are built flat, so the rules must see the expression the operator belongs to
    ASTNode operatorParent = getFlatOperatorParent(child1);
    if (operatorParent == null) operatorParent = getFlatOperatorParent(child2);
    if (operatorParent != null && operatorParent != myNode) {
      Block parent = new ErlangFormattingBlock(operatorParent, null, null, null, mySettings, myErlangSettings, mySpacingBuilder, -1, myAdjustedRange);
      return mySpacingBuilder.getSpacing(parent, child1, child2);
    }
    return mySpacingBuilder.getSpacing(this, child1, child2);
  }

  @Nullable
  private ASTNode getFlatOperatorParent(@Nullable Block child) {
    if (!myErlangSettings.UNIFORM_BINARY_EXPRESSIONS || !BINARY_EXPRESSIONS.contains(myNode.getElementType())) return null;
    if (!(child instanceof ErlangFormattingBlock)) return null;
    ASTNode node = ((ErlangFormattingBlock) child).getNode();
    if (node.getPsi() instanceof ErlangExpression || COMMENTS.contains(node.getElementType())) return null;
    ASTNode parent = node.getTreeParent();
    return parent != null && BINARY_EXPRESSIONS.contains(parent.getElementType()) ? parent : null;
  }

  private static boolean operatorWouldMerge(@NotNull ASTNode node1, @NotNull ASTNode node2) {
    ASTNode last = TreeUtil.findLastLeaf(node1);
    ASTNode first = TreeUtil.findFirstLeaf(node2);
    if (last == null || first == null) return false;
    if (!SPACED_OPERATORS.contains(last.getElementType()) && !SPACED_OPERATORS.contains(first.getElementType())) return false;
    String lastText = last.getText();
    String firstText = first.getText();
    if (lastText.isEmpty() || firstText.isEmpty()) return false;
    ErlangLexer lexer = new ErlangLexer(null);
    lexer.start(lastText + firstText);
    return lexer.getTokenEnd() != lastText.length();
  }

  @NotNull
  @Override
  public ChildAttributes getChildAttributes(int newChildIndex) {
    List<Block> subBlocks = getSubBlocks();
    if (newChildIndex > 0 && !subBlocks.isEmpty() && subBlocks.getFirst() instanceof FunHeadBlock funHead) {
      newChildIndex += funHead.getSubBlocks().size() - 1;
    }
    return getFlatChildAttributes(newChildIndex);
  }

  /**
   * Computes the attributes of a new child as if a {@link FunHeadBlock} were not there, with the index of the new child
   * among the sub-blocks whose {@link FunHeadBlock} is replaced by its own sub-blocks.
   */
  @NotNull
  private ChildAttributes getFlatChildAttributes(int newChildIndex) {
    Indent recoveredBodyIndent = getRecoveredBodyIndentAfterComments(newChildIndex);
    if (recoveredBodyIndent != null) return new ChildAttributes(recoveredBodyIndent, null);
    IElementType type = getPreviousElementType(newChildIndex);
    Indent childIndent = getChildIndent(myNode.getElementType(), newChildIndex);
    Alignment recoveredBodyAlignment = type == ERL_COMMA ? getRecoveredBodyAlignment(newChildIndex) : null;
    // the indent applies only when the platform did not build the block of the alignment
    Alignment alignment = recoveredBodyAlignment != null ? recoveredBodyAlignment : getChildAlignment(type);
    if (childIndent != null) return new ChildAttributes(childIndent, alignment);
    if (type != null) childIndent = getChildIndentByPreviousChild(type, newChildIndex);
    return new ChildAttributes(childIndent == null ? Indent.getNoneIndent() : childIndent, alignment);
  }

  /**
   * The parser's recovery can end a case or fun expression at the comma after a recovered expression (as at
   * {@code setup?PAR,} with {@code -define(PAR, ()).}), so the comma goes to the enclosing body. A new line after that
   * comma continues the innermost clause body that the recovery cut short: it takes the column of its last expression.
   */
  @Nullable
  private Alignment getRecoveredBodyAlignment(int newChildIndex) {
    if (newChildIndex < 2) return null;
    List<Block> flatSubBlocks = new ArrayList<>();
    for (Block subBlock : getSubBlocks()) {
      flatSubBlocks.addAll(subBlock instanceof FunHeadBlock ? subBlock.getSubBlocks() : List.of(subBlock));
    }
    Block block = flatSubBlocks.get(newChildIndex - 2);
    if (!(block instanceof ErlangFormattingBlock) || !(((ErlangFormattingBlock) block).getNode().getPsi() instanceof ErlangExpression) ||
      !block.isIncomplete()) {
      return null;
    }
    Alignment result = null;
    while (!block.getSubBlocks().isEmpty()) {
      Block last = block.getSubBlocks().getLast();
      if (block instanceof ErlangFormattingBlock && ((ErlangFormattingBlock) block).getNode().getElementType() == ERL_CLAUSE_BODY &&
        last.getAlignment() != null) {
        result = last.getAlignment();
      }
      block = last;
    }
    return result;
  }

  @Nullable
  private Alignment getChildAlignment(@Nullable IElementType type) {
    IElementType parentType = getNode().getElementType();
    List<Block> subBlocks = getSubBlocks();
    if (type != ERL_COMMA && myErlangSettings.NEW_LINE_BEFORE_COMMA) {
      if (BRACKETS_CONTAINERS.contains(parentType) || parentType == ERL_RECORD_TUPLE) {
        return subBlocks.getFirst().getAlignment();
      }
    }
    if (type == ERL_COMMA && myErlangSettings.ALIGN_MULTILINE_BLOCK) {
      if (BRACKETS_CONTAINERS.contains(parentType) || parentType == ERL_RECORD_TUPLE) {
        return subBlocks.size() > 1 ? subBlocks.get(1).getAlignment() : null;
      }
    }
    return null;
  }

  @Nullable
  private IElementType getPreviousElementType(int newChildIndex) {
    if (newChildIndex <= 0) return null;
    List<Block> flatSubBlocks = new ArrayList<>();
    for (Block subBlock : getSubBlocks()) {
      flatSubBlocks.addAll(subBlock instanceof FunHeadBlock ? subBlock.getSubBlocks() : List.of(subBlock));
    }
    Block block = flatSubBlocks.get(newChildIndex - 1);
    while (block instanceof ErlangFormattingBlock && !block.getSubBlocks().isEmpty()) {
      List<Block> subBlocks = block.getSubBlocks();
      Block childBlock = subBlocks.getLast();
      if (!(childBlock instanceof ErlangFormattingBlock)) break;
      else {
        ASTNode node = ((ErlangFormattingBlock) childBlock).getNode();
        PsiElement psi = node.getPsi();
        IElementType elementType = node.getElementType();
        if (elementType instanceof ErlangTokenType) break;
        if (psi instanceof LeafPsiElement || psi instanceof ErlangQAtom || psi instanceof ErlangQVar) break;
      }
      block = childBlock;
    }
    return block instanceof ErlangFormattingBlock ? ((ErlangFormattingBlock) block).getNode().getElementType() : null;
  }

  @Nullable
  private Indent getChildIndent(@Nullable IElementType type, int newChildIndex) {
    if (
      type == ERL_IF_EXPRESSION && newChildIndex == 1 ||
      type == ERL_CASE_EXPRESSION && newChildIndex == 1 ||
      type == ERL_BEGIN_END_EXPRESSION && newChildIndex == 1 ||
      type == ERL_MAYBE_EXPRESSION && (newChildIndex == 1 || newChildIndex == 3 || newChildIndex == 5) ||
      type == ERL_FUN_EXPRESSION && newChildIndex == 1 ||
      type == ERL_RECEIVE_EXPRESSION && (newChildIndex == 1 || newChildIndex == 3 || newChildIndex == 5) ||
      type == ERL_TRY_EXPRESSION && (newChildIndex == 1 || newChildIndex == 3 || newChildIndex == 5) ||
      (type == ERL_RECEIVE_EXPRESSION || type == ERL_TRY_EXPRESSION) && isAfterClauseKeyword(newChildIndex)) {
      return Indent.getNormalIndent(myErlangSettings.INDENT_RELATIVE);
    }

    if (type == ERL_IF_EXPRESSION || type == ERL_CASE_EXPRESSION || type == ERL_MAYBE_EXPRESSION ||
      type == ERL_RECEIVE_EXPRESSION || type == ERL_BEGIN_END_EXPRESSION || type == ERL_FUN_EXPRESSION) {
      IElementType previousElement = getPreviousElementType(newChildIndex);
      if (previousElement != null &&
        previousElement != ERL_OF && previousElement != ERL_AFTER && previousElement != ERL_SEMI) {
        return Indent.getSpaceIndent(0, myErlangSettings.INDENT_RELATIVE);
      }
    }

    if (type == ERL_BEGIN_END_BODY) return Indent.getNoneIndent();

    if (type == ERL_MAYBE_MATCH_EXPRS) return Indent.getNoneIndent();

    if (type == ERL_TRY_EXPRESSIONS_CLAUSE && (newChildIndex == 1 || startsLine(myNode))) return Indent.getNoneIndent();

    if (BLOCKS_TOKEN_SET.contains(type) || type == ERL_TYPED_RECORD_FIELDS) {
      return Indent.getNormalIndent(false);
    }

    boolean containerNormal = isContainerNormal(type);
    boolean containerContinuation = isContainerContinuation(type, containerNormal);

    if (containerNormal || containerContinuation) {
      IElementType previousElement = newChildIndex != 1 ? getPreviousElementType(newChildIndex) : null;
      if (newChildIndex == 1 ||
          newChildIndex == 2 && type == ERL_MAP_TUPLE ||
          previousElement == ERL_COMMA) {
        return containerContinuation ? Indent.getContinuationIndent() : Indent.getNormalIndent();
      }
    }

    return null;
  }

  /**
   * The clauses and the {@code ;} between them are children of a receive or try expression, so the index of a new
   * child after {@code of}, {@code catch} or {@code after} depends on the number of clauses before the keyword.
   */
  private boolean isAfterClauseKeyword(int newChildIndex) {
    List<Block> subBlocks = getSubBlocks();
    if (newChildIndex <= 0 || newChildIndex > subBlocks.size()) return false;
    Block previous = subBlocks.get(newChildIndex - 1);
    if (!(previous instanceof ErlangFormattingBlock)) return false;
    IElementType type = ((ErlangFormattingBlock) previous).getNode().getElementType();
    return type == ERL_OF || type == ERL_CATCH || type == ERL_AFTER;
  }

  private static boolean startsLine(@NotNull ASTNode node) {
    ASTNode prevLeaf = TreeUtil.prevLeaf(node);
    return prevLeaf == null || prevLeaf.getElementType() == TokenType.WHITE_SPACE && prevLeaf.textContains('\n');
  }

  /**
   * A function whose last child is a comma is one whose clause body the parser's recovery cut short (as at
   * {@code setup?PAR,} with {@code -define(PAR, ()).}): a new line after it continues the body.
   */
  @Override
  public boolean isIncomplete() {
    return super.isIncomplete() || endsInRecoveredComma();
  }

  private boolean endsInRecoveredComma() {
    if (myNode.getElementType() != ERL_FUNCTION) return false;
    ASTNode last = myNode.getLastChildNode();
    return last != null && last.getElementType() == ERL_COMMA;
  }

  /** With an indent, the function is the rest of a body that the recovery split: the new line keeps its column. */
  private static boolean startsAtColumnZero(@NotNull ASTNode node) {
    ASTNode prevLeaf = TreeUtil.prevLeaf(node);
    return prevLeaf == null || prevLeaf.getElementType() == TokenType.WHITE_SPACE && StringUtil.endsWithChar(prevLeaf.getChars(), '\n');
  }

  /**
   * A function that starts on the line of another one, as {@code hello(),} after {@code setup?PAR, } that the recovery
   * split: a new line after it keeps the indent of that line, or gets a body indent when that line is not indented.
   */
  @NotNull
  private Indent getIndentAfterFunctionOnLineOfAnother() {
    CharSequence text = myNode.getPsi().getContainingFile().getNode().getChars();
    int offset = myNode.getStartOffset();
    int lineStart = offset;
    while (lineStart > 0 && text.charAt(lineStart - 1) != '\n') lineStart--;
    CommonCodeStyleSettings.IndentOptions indentOptions = mySettings.getIndentOptions();
    int tabSize = Math.max((indentOptions != null ? indentOptions : CommonCodeStyleSettings.IndentOptions.DEFAULT_INDENT_OPTIONS).TAB_SIZE, 1);
    int column = 0;
    for (int i = lineStart; i < offset && (text.charAt(i) == ' ' || text.charAt(i) == '\t'); i++) {
      column = text.charAt(i) == '\t' ? (column / tabSize + 1) * tabSize : column + 1;
    }
    return column > 0 ? Indent.getSpaceIndent(column) : Indent.getNormalIndent();
  }

  /**
   * The recovery ends a function at {@code setup?PAR,} and leaves the comments after the comma to the file, so a new
   * line after them is a child of the file, not of the incomplete function: it continues the body of that function.
   */
  @Nullable
  private Indent getRecoveredBodyIndentAfterComments(int newChildIndex) {
    if (!(myNode.getPsi() instanceof ErlangFile)) return null;
    List<Block> subBlocks = getSubBlocks();
    for (int i = Math.min(newChildIndex, subBlocks.size()) - 1; i >= 0; i--) {
      if (!(subBlocks.get(i) instanceof ErlangFormattingBlock block)) return null;
      ASTNode node = block.getNode();
      if (COMMENTS.contains(node.getElementType())) continue;
      if (!block.endsInRecoveredComma()) return null;
      if (startsAtColumnZero(node)) return Indent.getNormalIndent();
      CharSequence text = myNode.getChars();
      int offset = node.getStartOffset();
      return Indent.getSpaceIndent(offset - StringUtil.lastIndexOf(text, '\n', 0, offset) - 1);
    }
    return null;
  }

  @Nullable
  private Indent getChildIndentByPreviousChild(@Nullable IElementType type, int newChildIndex) {
    if (getNode().getPsi() instanceof ErlangFunction && type == ERL_COMMA) {
      if (!startsLine(myNode)) return getIndentAfterFunctionOnLineOfAnother();
      return startsAtColumnZero(myNode) ? Indent.getNormalIndent() : Indent.getNoneIndent();
    }
    if (getNode().getPsi() instanceof ErlangFunction && type == ERL_SEMI) return Indent.getNoneIndent();

    if (type == ERL_SEMI || type == ERL_OF && newChildIndex == 3)  {
      return Indent.getNormalIndent(myErlangSettings.INDENT_RELATIVE);
    }

    return null;
  }

  @Override
  public boolean isLeaf() {
    return myNode.getFirstChildNode() == null;
  }

  public static boolean isContainerNormal(@Nullable IElementType type) {
    return type == ERL_ARGUMENT_LIST || type == ERL_LIST_COMPREHENSION ||
      CURLY_CONTAINERS.contains(type) || BRACKETS_CONTAINERS.contains(type);
  }

  public static boolean isContainerContinuation(@Nullable IElementType type, boolean containerNormal) {
    return !containerNormal && PARENTHESIS_CONTAINERS.contains(type);
  }
}
