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
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiReference;
import com.intellij.psi.util.PsiEditorUtil;
import com.intellij.psi.util.PsiTreeUtil;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.psi.impl.ErlangVarProcessor;
import org.intellij.erlang.quickfixes.ErlangQuickFixBase;
import org.intellij.erlang.statistics.ErlangUsageCounters;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import static org.intellij.erlang.psi.impl.ErlangPsiImplUtil.*;

public class ErlangUnboundVariableInspection extends ErlangInspectionBase {
  @NotNull
  @Override
  protected ErlangVisitor buildErlangVisitor(@NotNull final ProblemsHolder holder, @NotNull LocalInspectionToolSession session) {
    boolean hasMaybe = PsiTreeUtil.findChildOfType(session.getFile(), ErlangMaybeExpression.class) != null;
    return new ErlangVisitor() {
      @Override
      public void visitQVar(@NotNull ErlangQVar o) {
        if (!o.isValid() || inAtomAttribute(o) || isForceSkipped(o) || inSpecification(o)
            || inDefine(o) || inCallback(o) || inRecordDefinition(o)) {
          return;
        }
        // a segment size or a map key in a pattern is a use of a variable, not a binding
        boolean binding = isVariableBinding(o);
        if (binding) {
          if (!hasMaybe || isShadowingBinding(o)) return;
          String unsafeConstruct = findUnsafeMaybeConstruct(o);
          if (unsafeConstruct != null && o.getReference().resolve() == null) {
            registerProblem(holder, o, "Variable '" + o.getText() + "' is unsafe in '" + unsafeConstruct + "'");
          }
          return;
        }
        PsiReference reference = o.getReference();
        if (reference.resolve() == null) {
          String unsafeConstruct = hasMaybe ? findUnsafeMaybeConstruct(o) : null;
          if (unsafeConstruct != null) {
            registerProblem(holder, o, "Variable '" + o.getText() + "' is unsafe in '" + unsafeConstruct + "'");
            return;
          }
          LocalQuickFix[] fixes = findAnchor(o) != null ? new LocalQuickFix[]{new ErlangIntroduceVariableQuickFix()} : LocalQuickFix.EMPTY_ARRAY;
          registerProblem(holder, o, "Variable " + "'" + o.getText() + "' is unbound", fixes);
        }
      }
    };
  }

  private static boolean isVariableBinding(@NotNull ErlangQVar o) {
    return !isBinaryWidthExpression(o) && !inMapPatternKey(o)
           && (inArgumentDefinition(o) && !inArgumentList(o) || inDefinitionBeforeArgumentList(o) || inLeftPartOfAssignment(o));
  }

  // a fun parameter, a named fun name, or a comprehension generator pattern shadows any outer variable
  private static boolean isShadowingBinding(@NotNull ErlangQVar o) {
    ErlangArgumentDefinition def = PsiTreeUtil.getParentOfType(o, ErlangArgumentDefinition.class, true,
                                                               ErlangClauseBody.class, ErlangMaybeExpression.class);
    if (def != null) {
      PsiElement defParent = def.getParent();
      if (defParent instanceof ErlangFunClause clause && clause.getArgumentDefinition() == def) return true;
      if (defParent instanceof ErlangLcExpression) return true;
    }
    ErlangArgumentDefinitionList argList = PsiTreeUtil.getParentOfType(o, ErlangArgumentDefinitionList.class, true,
                                                                       ErlangClauseBody.class, ErlangMaybeExpression.class);
    return argList != null && argList.getParent() instanceof ErlangFunClause;
  }

  @Nullable
  private static String findUnsafeMaybeConstruct(@NotNull ErlangQVar o) {
    String name = o.getText();
    for (PsiElement child = o, parent = o.getParent();
         parent != null && !(parent instanceof ErlangFunctionClause) && !(parent instanceof PsiFile);
         child = parent, parent = parent.getParent()) {
      if (parent instanceof ErlangMaybeExpression maybe) {
        if (child instanceof ErlangCrClause && bindsVariable(maybe.getMaybeMatchExprs(), name)) {
          return "maybe";
        }
      }
      else if (parent instanceof ErlangFakeBinaryExpression match && ErlangVarProcessor.isEvaluatedMatch(match)
               && match.getLeft() == child && match.getRight() != null) {
        String unsafe = findUnsafeInPrecedingElement(match.getRight(), name);
        if (unsafe != null) return unsafe;
      }
      else if (parent instanceof ErlangTryExpression tryExpr && child instanceof ErlangCrClause) {
        var clauses = tryExpr.getTryExpressionsClauseList();
        if (!clauses.isEmpty()) {
          String unsafe = findUnsafeInPrecedingElement(clauses.get(0), name);
          if (unsafe != null) return unsafe;
        }
      }
      else if (parent instanceof ErlangClauseBody || parent instanceof ErlangMaybeMatchExprs
               || parent instanceof ErlangBeginEndExpression || parent instanceof ErlangTryExpressionsClause) {
        for (PsiElement prev = child.getPrevSibling(); prev != null; prev = prev.getPrevSibling()) {
          String unsafe = findUnsafeInPrecedingElement(prev, name);
          if (unsafe != null) return unsafe;
        }
      }
    }
    return null;
  }

  @Nullable
  private static String findUnsafeInPrecedingElement(@Nullable PsiElement root, @NotNull String name) {
    if (root == null) return null;
    if (root instanceof ErlangFunExpression || root instanceof ErlangListComprehension
        || root instanceof ErlangCaseExpression || root instanceof ErlangReceiveExpression
        || root instanceof ErlangIfExpression || root instanceof ErlangTryExpression) {
      return null;
    }
    if (root instanceof ErlangMaybeExpression maybe) {
      if (bindsVariable(maybe.getMaybeMatchExprs(), name)) return "maybe";
      for (ErlangCrClause clause : maybe.getCrClauseList()) {
        if (bindsVariable(clause, name)) return "else";
      }
      return null;
    }
    for (PsiElement child = root.getLastChild(); child != null; child = child.getPrevSibling()) {
      String unsafe = findUnsafeInPrecedingElement(child, name);
      if (unsafe != null) return unsafe;
    }
    return null;
  }

  private static boolean bindsVariable(@Nullable PsiElement root, @NotNull String name) {
    if (root == null) return false;
    if (root instanceof ErlangFunExpression || root instanceof ErlangListComprehension
        || root instanceof ErlangTryClauses) {
      return false;
    }
    if (root instanceof ErlangQVar var) {
      return name.equals(var.getText()) && isVariableBinding(var);
    }
    for (PsiElement child = root.getFirstChild(); child != null; child = child.getNextSibling()) {
      if (bindsVariable(child, name)) return true;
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
