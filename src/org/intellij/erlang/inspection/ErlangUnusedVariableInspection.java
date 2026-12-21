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

import com.intellij.codeInspection.ProblemHighlightType;
import com.intellij.codeInspection.ProblemsHolder;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiPolyVariantReference;
import com.intellij.psi.PsiReference;
import com.intellij.psi.ResolveResult;
import com.intellij.psi.search.LocalSearchScope;
import com.intellij.psi.search.searches.ReferencesSearch;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.util.Query;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.intellij.erlang.psi.impl.ErlangVarProcessor;
import org.intellij.erlang.quickfixes.ErlangRenameVariableFix;
import org.jetbrains.annotations.NotNull;

import java.util.HashSet;
import java.util.Set;

import static org.intellij.erlang.psi.impl.ErlangPsiImplUtil.*;

public class ErlangUnusedVariableInspection extends ErlangInspectionBase {
  @Override
  protected void checkFile(@NotNull ErlangFile file, @NotNull final ProblemsHolder problemsHolder) {
    for (ErlangFunction function : file.getFunctions()) {
      for (final ErlangFunctionClause functionClause : function.getFunctionClauseList()) {
        functionClause.accept(new ErlangRecursiveVisitor() {
          private Set<String> myUnboundSizes;

          @Override
          public void visitQVar(@NotNull ErlangQVar o) {
            if (isForceSkipped(o) || isBinaryWidthExpression(o) || inMapPatternKey(o) || !inLeftPartOfAssignment(o) && (!inArgumentDefinition(o) || inArgumentList(o) && !inDefinitionBeforeArgumentList(o))) return;

            PsiReference reference = o.getReference();
            PsiElement resolve = reference.resolve();
            if (resolve != null) return;

            Query<PsiReference> search = ReferencesSearch.search(o, new LocalSearchScope(functionClause));
            // stop at the first use: collecting all references of every binding is quadratic in the number of clauses
            boolean used = !search.forEach(ref -> {
              PsiElement element = ref.getElement();
              if (isNamedFunClauseName(element)) return true;
              if (ErlangPsiImplUtil.fromTheSameCaseExpression(o, element) && !resolvesTo(ref, o)) {
                return true;
              }
              return false;
            });
            if (used) return;
            // like erlc, a segment size or a map key in the same non-shadowing pattern that names the variable
            // but is unbound counts as its use: the size or key is reported as unbound instead
            if (getUnboundSizes().contains(o.getText()) || hasUnboundMapKeyInSamePattern(o)) return;

            registerProblem(problemsHolder, o, "Unused variable " + "'" + o.getText() + "'", null,
              ProblemHighlightType.LIKE_UNUSED_SYMBOL, new ErlangRenameVariableFix());
          }

          private boolean hasUnboundMapKeyInSamePattern(@NotNull ErlangQVar o) {
            PsiElement pattern = ErlangVarProcessor.getPattern(o);
            if (pattern == null
                || pattern.getParent() instanceof ErlangFunClause
                || pattern.getParent() instanceof ErlangLcExpression) {
              return false;
            }
            String name = o.getText();
            for (ErlangQVar v : PsiTreeUtil.findChildrenOfType(pattern, ErlangQVar.class)) {
              if (name.equals(v.getText()) && inMapPatternKey(v) && ErlangVarProcessor.getPattern(v) == pattern && v.getReference().resolve() == null) {
                return true;
              }
            }
            return false;
          }

          @NotNull
          private Set<String> getUnboundSizes() {
            if (myUnboundSizes == null) {
              myUnboundSizes = new HashSet<>();
              for (ErlangQVar v : PsiTreeUtil.findChildrenOfType(functionClause, ErlangQVar.class)) {
                if (isBinaryWidthExpression(v) && v.getReference().resolve() == null) myUnboundSizes.add(v.getText());
              }
            }
            return myUnboundSizes;
          }
        });
      }
    }
  }

  private static boolean resolvesTo(@NotNull PsiReference ref, @NotNull ErlangQVar target) {
    if (ref instanceof PsiPolyVariantReference polyRef) {
      for (ResolveResult result : polyRef.multiResolve(false)) {
        if (target.isEquivalentTo(result.getElement())) return true;
      }
      return false;
    }
    return target.isEquivalentTo(ref.resolve());
  }
}
