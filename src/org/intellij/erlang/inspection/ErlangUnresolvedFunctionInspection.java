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

import com.intellij.codeInspection.LocalInspectionToolSession;
import com.intellij.codeInspection.LocalQuickFix;
import com.intellij.codeInspection.ProblemsHolder;
import com.intellij.openapi.progress.ProgressManager;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiReference;
import com.intellij.psi.SmartPointerManager;
import com.intellij.psi.SmartPsiElementPointer;
import com.intellij.psi.impl.source.tree.LeafPsiElement;
import com.intellij.psi.search.searches.ReferencesSearch;
import com.intellij.psi.util.CachedValueProvider;
import com.intellij.psi.util.CachedValuesManager;
import com.intellij.psi.util.PsiModificationTracker;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.ErlangTypes;
import org.intellij.erlang.macrolayer.ErlangMacroLayerTokenReference;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.psi.impl.ErlangMacroResolve;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.intellij.erlang.quickfixes.ErlangCreateFunctionQuickFix;
import org.intellij.erlang.quickfixes.ErlangCreateFunctionQuickFix.FunctionTextProvider;
import org.intellij.erlang.refactoring.ErlangRefactoringUtil;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.HashMap;
import java.util.List;
import java.util.Map;

public class ErlangUnresolvedFunctionInspection extends ErlangInspectionBase {
  @NotNull
  @Override
  protected ErlangVisitor buildErlangVisitor(@NotNull final ProblemsHolder holder,
                                             @NotNull LocalInspectionToolSession session) {
    return new ErlangVisitor() {
      @Override
      public void visitFunctionCallExpression(@NotNull ErlangFunctionCallExpression call) {
        PsiReference reference = call.getReference();
        PsiElement parent = call.getParent();
        ErlangModuleRef moduleRef = parent instanceof ErlangGlobalFunctionCallExpression ?
                                    ((ErlangGlobalFunctionCallExpression) parent).getModuleRef() : null;
        if (call.getQAtom().getMacros() != null ||
            moduleRef != null && moduleRef.getQAtom().getMacros() != null ||
            !(reference instanceof ErlangFunctionReference) || reference.resolve() != null ||
            moduleRef == null && isPreprocessorDefinedTest(call)) {
          return;
        }

        String name = call.getName();
        int arity = call.getArgumentList().getExpressionList().size();
        String presentation = ErlangPsiImplUtil.createFunctionNameTextPresentation(name, arity);
        String fixMessage = "Create Function " + (moduleRef != null ? moduleRef.getText() + ":" : "") + presentation;

        LocalQuickFix[] fixes = parent instanceof ErlangGenericFunctionCallExpression ||
                                parent instanceof ErlangGlobalFunctionCallExpression ? new LocalQuickFix[0] :
                                new LocalQuickFix[]{createFix(call, fixMessage)};

        registerProblem(holder, call.getNameIdentifier(), "Unresolved function " + presentation, fixes);
      }

      /** {@code foo} in {@code foo?PAR}: a plain atom in the tree, a call of foo/0 after expansion. */
      @Override
      public void visitAtom(@NotNull ErlangAtom o) {
        inspectToken(o.getNameIdentifier(), o);
      }

      /** An atom token that error recovery left bare, which a call names after expansion. */
      @Override
      public void visitElement(@NotNull PsiElement o) {
        if (o instanceof LeafPsiElement leaf && leaf.getElementType() == ErlangTypes.ERL_ATOM_NAME && !(o.getParent() instanceof ErlangAtom)) {
          inspectToken(o, o);
        }
      }

      private void inspectToken(@NotNull PsiElement token, @NotNull PsiElement target) {
        String presentation = ErlangMacroLayerTokenReference.unresolvedFunctionAt(token);
        if (presentation != null) registerProblem(holder, target, "Unresolved function " + presentation);
      }

      @Override
      public void visitSpecFun(@NotNull ErlangSpecFun o) {
        inspect(o, o.getQAtom(), o.getReference());
      }

      @Override
      public void visitFunctionWithArity(@NotNull ErlangFunctionWithArity o) {
        inspect(o, o.getQAtom(), o.getReference());
      }

      private void inspect(PsiElement what, ErlangQAtom target, @Nullable PsiReference reference) {
        if (PsiTreeUtil.getParentOfType(what, ErlangCallbackSpec.class) != null || target.getMacros() != null ||
            !(reference instanceof ErlangFunctionReference r) || reference.resolve() != null) {
          return;
        }

        int arity = r.getArity();
        String name = r.getName();
        if (arity < 0 || name == null) return;

        String functionPresentation = ErlangPsiImplUtil.createFunctionNameTextPresentation(name, arity);
        String fixMessage = "Create Function " + functionPresentation;

        LocalQuickFix[] qfs = PsiTreeUtil.getNextSiblingOfType(what, ErlangModuleRef.class) != null ?
          new LocalQuickFix[]{} : new LocalQuickFix[]{new ErlangCreateFunctionQuickFix(fixMessage, name, arity)};

        registerProblem(holder, target, "Unresolved function " + functionPresentation, qfs);
      }
    };
  }

  /**
   * {@code defined(Macro)} in an {@code -if(...)} or {@code -elif(...)} condition, which epp evaluates itself, or in the
   * body of a macro that is used, and used only in such conditions ({@code -define(HAS(M), defined(M)).} with
   * {@code -if(?HAS(DEBUG)).}).
   */
  private static boolean isPreprocessorDefinedTest(@NotNull ErlangFunctionCallExpression call) {
    if (!"defined".equals(call.getName()) || call.getArgumentList().getExpressionList().size() != 1) return false;
    if (isInIfCondition(call)) return true;
    ErlangMacrosDefinition definition = PsiTreeUtil.getParentOfType(call, ErlangMacrosDefinition.class);
    return definition != null && CachedValuesManager.getCachedValue(definition, () -> CachedValueProvider.Result.create(
      isUsedOnlyInIfConditions(definition, new HashMap<>()), PsiModificationTracker.MODIFICATION_COUNT));
  }

  private static boolean isInIfCondition(@NotNull PsiElement element) {
    PsiElement attribute = PsiTreeUtil.getParentOfType(element, ErlangIfAtomAttribute.class, ErlangAtomAttribute.class);
    return attribute instanceof ErlangIfAtomAttribute ||
           attribute instanceof ErlangAtomAttribute atomAttribute && "elif".equals(atomAttribute.getName());
  }

  /**
   * The macro has uses, and each is in an {@code -if}/{@code -elif} condition or in the body of such a macro.
   * {@code answers} holds the macros already asked about; one still being asked about (a cycle) counts as not such a use.
   */
  private static boolean isUsedOnlyInIfConditions(@NotNull ErlangMacrosDefinition definition,
                                                  @NotNull Map<ErlangMacrosDefinition, Boolean> answers) {
    Boolean known = answers.putIfAbsent(definition, false);
    if (known != null) return known;
    boolean[] used = {false};
    boolean onlyInConditions = ReferencesSearch.search(definition).forEach(reference -> {
      ProgressManager.checkCanceled();
      PsiElement element = reference.getElement();
      // -ifdef, -ifndef and -undef name the macro without expanding it
      if (element instanceof ErlangMacrosName name && ErlangMacroResolve.directiveOf(name) != null) return true;
      used[0] = true;
      if (isInIfCondition(element)) return true;
      ErlangMacrosDefinition outer = PsiTreeUtil.getParentOfType(element, ErlangMacrosDefinition.class);
      return outer != null && isUsedOnlyInIfConditions(outer, answers);
    });
    boolean answer = used[0] && onlyInConditions;
    answers.put(definition, answer);
    return answer;
  }

  private static ErlangCreateFunctionQuickFix createFix(@NotNull ErlangFunctionCallExpression call,
                                                        @NotNull String fixMessage) {
    final SmartPsiElementPointer<ErlangFunctionCallExpression> myPointer =
      SmartPointerManager.getInstance(call.getProject()).createSmartPsiElementPointer(call);
    return new ErlangCreateFunctionQuickFix(fixMessage, new FunctionTextProvider() {
      @NotNull
      @Override
      public String getName() {
        ErlangFunctionCallExpression call = myPointer.getElement();
        assert call != null;
        String name = call.getName();
        return ErlangPsiImplUtil.toFunctionNameText(name);
      }

      @NotNull
      @Override
      public List<String> getArguments() {
        ErlangFunctionCallExpression call = myPointer.getElement();
        assert call != null;
        List<ErlangExpression> expressions = call.getArgumentList().getExpressionList();
        return ContainerUtil.map(expressions, ErlangRefactoringUtil::shorten);
      }
    });
  }
}