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

package org.intellij.erlang.refactoring;

import com.intellij.lang.ASTNode;
import com.intellij.lang.Language;
import com.intellij.lang.refactoring.InlineActionHandler;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.editor.Editor;
import com.intellij.openapi.project.Project;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiReference;
import com.intellij.psi.impl.source.codeStyle.CodeEditUtil;
import com.intellij.psi.impl.source.tree.LeafPsiElement;
import com.intellij.psi.search.searches.ReferencesSearch;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.refactoring.HelpID;
import com.intellij.refactoring.util.CommonRefactoringUtil;
import org.intellij.erlang.ErlangLanguage;
import org.intellij.erlang.ErlangTypes;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.psi.impl.ErlangElementFactory;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;

public class ErlangInlineVariableHandler extends InlineActionHandler {
  private static final String REFACTORING_NAME = "Inline variable";

  @Override
  public boolean isEnabledForLanguage(Language l) {
    return l == ErlangLanguage.INSTANCE;
  }

  @Override
  public boolean canInlineElement(PsiElement element) {
    return element instanceof ErlangQVar;
  }

  @Override
  public void inlineElement(final Project project, Editor editor, PsiElement element) {
    if (!(element instanceof ErlangQVar)) return;

    PsiElement parent = element.getParent();
    if (!(parent instanceof ErlangMaxExpression)) return; // popup?
    final PsiElement assignment = parent.getParent();
    if (!(assignment instanceof ErlangAssignmentExpression)) {
      CommonRefactoringUtil.showErrorHint(project, editor, "Not in assignment expression.", REFACTORING_NAME, HelpID.INLINE_VARIABLE);
      return;
    }

    if (((ErlangAssignmentExpression) assignment).getLeft() != parent) return;

    final ErlangExpression rightWithoutParentheses = ErlangPsiImplUtil.getNotParenthesizedExpression(((ErlangAssignmentExpression) assignment).getRight());

    if (rightWithoutParentheses == null) {
      CommonRefactoringUtil.showErrorHint(project, editor, "Cannot perform 'inline variable': variable should have an initializer.", REFACTORING_NAME, HelpID.INLINE_VARIABLE);
      return;
    }

    if (ErlangPsiImplUtil.inArgumentDefinition(assignment) || ErlangPsiImplUtil.inLeftPartOfAssignment(assignment)) {
      CommonRefactoringUtil.showErrorHint(project, editor, "Cannot perform 'inline variable': variable is bound in a pattern.", REFACTORING_NAME, HelpID.INLINE_VARIABLE);
      return;
    }

    WriteCommandAction.writeCommandAction(project, element.getContainingFile())
      .withName("Inline variable")
      .run(() -> {
        for (PsiReference psiReference : ReferencesSearch.search(element).findAll()) {
          PsiElement host = psiReference.getElement();
          PsiElement expr = host.getParent();
          ASTNode replacementNode = null;

          if (expr instanceof ErlangMaxExpression) {
            if (needsParentheses(expr, rightWithoutParentheses)) {
              replacementNode = expr.replace(ErlangPsiImplUtil.wrapWithParentheses(rightWithoutParentheses)).getNode();
            }
            else {
              replacementNode = expr.replace(rightWithoutParentheses).getNode();
            }
          }
          else if (expr instanceof ErlangFunExpression) {
            replacementNode = host.replace(rightWithoutParentheses).getNode();
          }
          else if (expr instanceof ErlangGenericFunctionCallExpression) {
            replacementNode = substituteFunctionCall(project, host, rightWithoutParentheses).getNode();
          }

          if (replacementNode != null) {
            CodeEditUtil.markToReformat(replacementNode, true);
          }
        }

        if (!isStatement(assignment)) {
          CodeEditUtil.markToReformat(assignment.replace(((ErlangAssignmentExpression) assignment).getRight()).getNode(), true);
          return;
        }

        PsiElement comma = PsiTreeUtil.getNextSiblingOfType(assignment, LeafPsiElement.class);
        if (comma != null && comma.getNode().getElementType() == ErlangTypes.ERL_COMMA) {
          comma.delete();
        }

        assignment.delete();
      });
  }

  private static boolean isStatement(PsiElement expression) {
    PsiElement parent = expression.getParent();
    return parent instanceof ErlangClauseBody || parent instanceof ErlangBeginEndBody ||
           parent instanceof ErlangTryExpressionsClause || parent instanceof ErlangMaybeMatchExprs ||
           parent instanceof ErlangMacrosBody;
  }

  private static boolean needsParentheses(PsiElement usage, ErlangExpression value) {
    PsiElement parent = usage.getParent();
    if (parent instanceof ErlangTupleExpression || parent instanceof ErlangListExpression || isListComprehension(parent)
      || parent instanceof ErlangCaseExpression || parent instanceof ErlangParenthesizedExpression) {
      return false;
    }
    int parentPrecedence = parent instanceof ErlangBinElement
                           ? ErlangPsiImplUtil.getExpressionPrecedence(usage)
                           : ErlangPsiImplUtil.getExpressionPrecedence(parent);
    int valuePrecedence = ErlangPsiImplUtil.getExpressionPrecedence(value);
    if (parentPrecedence != valuePrecedence) return parentPrecedence > valuePrecedence;
    if (parent instanceof ErlangCompOpExpression || parent instanceof ErlangPrefixExpression) return true;
    boolean isLeftOperand = PsiTreeUtil.getChildOfType(parent, ErlangExpression.class) == usage;
    if (parent instanceof ErlangAdditiveExpression || parent instanceof ErlangMultiplicativeExpression) return !isLeftOperand;
    if (parent instanceof ErlangListOpExpression || parent instanceof ErlangSendExpression || parent instanceof ErlangAssignmentExpression) {
      return isLeftOperand;
    }
    return false;
  }

  private static boolean isListComprehension(PsiElement element) {
    return element instanceof ErlangListComprehension && element.getNode().getFirstChildNode().getElementType() == ErlangTypes.ERL_BRACKET_LEFT;
  }

  private static PsiElement substituteFunctionCall(Project project, PsiElement variable, ErlangExpression variableValue) {
    if (!(variableValue instanceof ErlangFunExpression funExpression)) {
      boolean isMaxExpression = ErlangPsiImplUtil.getExpressionPrecedence(variableValue) >= 12;
      return variable.replace(isMaxExpression ? variableValue : ErlangPsiImplUtil.wrapWithParentheses(variableValue));
    }

    if (null != funExpression.getFunClauses()) return variable.replace(variableValue);

    ErlangFunctionWithArity functionWithArity = funExpression.getFunctionWithArity();
    PsiElement function = functionWithArity != null ? functionWithArity.getQAtom() : null;

    if (function == null) return variable; //the condition is always false

    function = variable.replace(function);

    PsiElement parent = function.getParent();
    ErlangModuleRef moduleRef = funExpression.getModuleRef();
    PsiElement module = moduleRef != null ? moduleRef.getQAtom() : null;
    if (module == null) module = funExpression.getQVar();

    if (module == null || parent == null) return function;

    parent.addBefore(module, function);
    parent.addBefore(ErlangElementFactory.createLeafFromText(project, ":"), function);

    return parent;
  }
}
