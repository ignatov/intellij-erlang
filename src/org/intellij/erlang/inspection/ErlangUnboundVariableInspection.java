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

package org.intellij.erlang.inspection;

import com.intellij.codeInsight.template.Template;
import com.intellij.codeInsight.template.TemplateManager;
import com.intellij.codeInsight.template.impl.ConstantNode;
import com.intellij.codeInspection.LocalInspectionToolSession;
import com.intellij.codeInspection.LocalQuickFix;
import com.intellij.codeInspection.ProblemDescriptor;
import com.intellij.codeInspection.ProblemsHolder;
import com.intellij.openapi.editor.Editor;
import com.intellij.openapi.project.Project;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiReference;
import com.intellij.psi.util.PsiEditorUtil;
import com.intellij.psi.util.PsiTreeUtil;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.psi.impl.ErlangVarProcessor;
import org.intellij.erlang.quickfixes.ErlangQuickFixBase;
import org.intellij.erlang.statistics.ErlangUsageCounters;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.HashMap;
import java.util.Map;

import static org.intellij.erlang.psi.impl.ErlangPsiImplUtil.*;

public class ErlangUnboundVariableInspection extends ErlangInspectionBase {
  @NotNull
  @Override
  protected ErlangVisitor buildErlangVisitor(@NotNull final ProblemsHolder holder, @NotNull LocalInspectionToolSession session) {
    return new ErlangVisitor() {
      private final Map<ErlangFunctionClause, Boolean> myHasMaybeInClause = new HashMap<>();

      @Override
      public void visitQVar(@NotNull ErlangQVar o) {
        if (!o.isValid()) return;
        if (inAtomAttribute(o) || isForceSkipped(o) || inSpecification(o) || inDefine(o)
            || inCallback(o) || inRecordDefinition(o)) {
          return;
        }
        if (isBinding(o)) {
          ErlangFunctionClause clause = PsiTreeUtil.getParentOfType(o, ErlangFunctionClause.class);
          if (clause != null
              && myHasMaybeInClause.computeIfAbsent(clause, c -> PsiTreeUtil.findChildOfType(c, ErlangMaybeExpression.class) != null)
              && !isShadowingBinding(o)
              && o.getReference().resolve() == null
              && isUnsafeInMaybe(o)) {
            registerProblem(holder, o, "Variable '" + o.getText() + "' is unsafe in 'maybe'");
          }
          return;
        }
        PsiReference reference = o.getReference();
        if (reference.resolve() == null) {
          LocalQuickFix[] fixes = findAnchor(o) != null ? new LocalQuickFix[]{new ErlangIntroduceVariableQuickFix()} : LocalQuickFix.EMPTY_ARRAY;
          registerProblem(holder, o, "Variable " + "'" + o.getText() + "' is unbound", fixes);
        }
      }
    };
  }

  private static boolean isBinding(@NotNull ErlangQVar o) {
    // a segment size or a map key in a pattern is a use of a variable, not a binding
    return !isBinaryWidthExpression(o) && !inMapPatternKey(o)
           && (inArgumentDefinition(o) && !inArgumentList(o) || inDefinitionBeforeArgumentList(o) || inLeftPartOfAssignment(o));
  }

  private static boolean isShadowingBinding(@NotNull ErlangQVar o) {
    ErlangArgumentDefinition def = PsiTreeUtil.getParentOfType(o, ErlangArgumentDefinition.class, true, ErlangClauseBody.class);
    if (def == null) return false;
    PsiElement parent = def.getParent();
    if (parent instanceof ErlangFunClause || parent instanceof ErlangLcExpression) return true;
    if (parent instanceof ErlangArgumentDefinitionList list) {
      PsiElement grandParent = list.getParent();
      return grandParent instanceof ErlangFunClause || grandParent instanceof ErlangFunctionClause;
    }
    return false;
  }

  private static boolean isUnsafeInMaybe(@NotNull ErlangQVar o) {
    String name = o.getText();
    for (PsiElement child = o, parent = o.getParent();
         parent != null && !(parent instanceof ErlangFunctionClause);
         child = parent, parent = parent.getParent()) {
      if (parent instanceof ErlangMaybeExpression maybe) {
        ErlangMaybeMatchExprs exprs = maybe.getMaybeMatchExprs();
        if (exprs != null && child != exprs && bindsVariableInMaybe(exprs, name)) return true;
      }
      else if (parent instanceof ErlangCaseExpression caseExpr) {
        ErlangExpression head = caseExpr.getExpression();
        if (head != null && child != head && containsMaybeBinding(head, name)) return true;
      }
      else if (parent instanceof ErlangTryExpression tryExpr && child instanceof ErlangCrClause) {
        ErlangTryExpressionsClause body = PsiTreeUtil.getChildOfType(tryExpr, ErlangTryExpressionsClause.class);
        if (body != null && containsMaybeBinding(body, name)) return true;
      }
      else if (parent instanceof ErlangFakeBinaryExpression match
               && ErlangVarProcessor.isEvaluatedMatch(match)
               && match.getLeft() == child) {
        ErlangExpression right = match.getRight();
        if (right != null && containsMaybeBinding(right, name)) return true;
      }
      else if (parent instanceof ErlangClauseBody
               || parent instanceof ErlangMaybeMatchExprs
               || parent instanceof ErlangBeginEndBody
               || parent instanceof ErlangTryExpressionsClause) {
        for (PsiElement prev = child.getPrevSibling(); prev != null; prev = prev.getPrevSibling()) {
          if (containsMaybeBinding(prev, name)) return true;
        }
      }
    }
    return false;
  }

  private static boolean containsMaybeBinding(@NotNull PsiElement root, @NotNull String name) {
    if (root instanceof ErlangFunExpression || root instanceof ErlangListComprehension || root instanceof ErlangTryClauses) {
      return false;
    }
    if (root instanceof ErlangMaybeExpression) {
      return bindsVariableInMaybe(root, name);
    }
    for (PsiElement child = root.getFirstChild(); child != null; child = child.getNextSibling()) {
      if (containsMaybeBinding(child, name)) return true;
    }
    return false;
  }

  private static boolean bindsVariableInMaybe(@NotNull PsiElement root, @NotNull String name) {
    if (root instanceof ErlangFunExpression || root instanceof ErlangListComprehension || root instanceof ErlangTryClauses) {
      return false;
    }
    if (root instanceof ErlangQVar var) {
      return name.equals(var.getText()) && isBinding(var);
    }
    for (PsiElement child = root.getFirstChild(); child != null; child = child.getNextSibling()) {
      if (bindsVariableInMaybe(child, name)) return true;
    }
    return false;
  }

  @Nullable
  private static PsiElement findAnchor(@NotNull PsiElement psiElement) {
    PsiElement anchor = psiElement;
    while (anchor != null && !(anchor.getParent() instanceof ErlangClauseBody)) {
      anchor = anchor.getParent();
    }
    return anchor;
  }

  private static class ErlangIntroduceVariableQuickFix extends ErlangQuickFixBase {
    @NotNull
    @Override
    public String getFamilyName() {
      return "Introduce variable";
    }

    @Override
    public void applyFix(@NotNull Project project, @NotNull ProblemDescriptor descriptor) {
      ErlangUsageCounters.countQuickFix(project, getClass());
      PsiElement psiElement = descriptor.getPsiElement();
      if (!(psiElement instanceof ErlangQVar)) return;

      PsiElement anchor = findAnchor(psiElement);

      if (anchor != null) {
        Editor editor = PsiEditorUtil.findEditor(anchor);
        if (editor == null) return;

        editor.getCaretModel().moveToOffset(anchor.getTextRange().getStartOffset());

        TemplateManager manager = TemplateManager.getInstance(project);
        Template template = manager.createTemplate("", "");

        template.addTextSegment(((ErlangQVar) psiElement).getName());
        template.addTextSegment(" = ");
        template.addVariable(new ConstantNode("unbound"), true);
        template.addTextSegment("");
        template.addEndVariable();
        template.addTextSegment(",\n");

        manager.startTemplate(editor, template);

      }
    }
  }
}
