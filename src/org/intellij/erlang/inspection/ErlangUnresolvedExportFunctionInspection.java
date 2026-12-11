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
import com.intellij.codeInspection.ProblemsHolder;
import com.intellij.openapi.progress.ProgressManager;
import com.intellij.psi.PsiComment;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiErrorElement;
import com.intellij.psi.PsiReference;
import com.intellij.psi.PsiWhiteSpace;
import com.intellij.psi.util.PsiTreeUtil;
import org.intellij.erlang.bif.ErlangBifTable;
import org.intellij.erlang.macrolayer.ErlangMacroLayer;
import org.intellij.erlang.psi.ErlangAtom;
import org.intellij.erlang.psi.ErlangExportFunction;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.ErlangVisitor;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.intellij.erlang.quickfixes.ErlangCreateFunctionQuickFix;
import org.jetbrains.annotations.NotNull;

public class ErlangUnresolvedExportFunctionInspection extends ErlangInspectionBase {
  @NotNull
  @Override
  protected ErlangVisitor buildErlangVisitor(@NotNull final ProblemsHolder holder,
                                             @NotNull LocalInspectionToolSession session) {
    return new ErlangVisitor() {
      @Override
      public void visitExportFunction(@NotNull ErlangExportFunction o) {
        PsiReference reference = o.getReference();
        PsiElement target = reference.resolve();
        if (target != null && !isOnlyARecoveryFunction(target)) return;

        int arity = ErlangPsiImplUtil.getArity(o.getInteger());
        ErlangAtom atom = o.getQAtom().getAtom();
        if (arity < 0 || atom == null) return;

        String name = atom.getName();
        String functionPresentation = ErlangPsiImplUtil.createFunctionNameTextPresentation(name, arity);
        String fixMessage = "Create Function " + functionPresentation;

        registerProblem(holder, o, "Unresolved function " + functionPresentation,
                        new ErlangCreateFunctionQuickFix(fixMessage, name, arity));
      }
    };
  }

  // the rest of a split form (setup?PAR, hello().) is no function of the source, no header defines one or may make
  // one with a macro, and the compiler does not generate it (module_info/0,1) (#2201)
  private static boolean isOnlyARecoveryFunction(@NotNull PsiElement target) {
    return target instanceof ErlangFunction f && target.getContainingFile() instanceof ErlangFile file &&
           !ErlangBifTable.isBif("", f.getName(), f.getArity()) &&
           ErlangMacroLayer.isOnlyARecoveryFunction(f) &&
           ErlangPsiImplUtil.getErlangFunctionsFromIncludes(file, false, f.getName(), f.getArity()).isEmpty() &&
           !anIncludedFileMayMakeAFunction(file);
  }

  // the layer expands no header: a top-level macro form there (?DEF(hello).) may make any function
  private static boolean anIncludedFileMayMakeAFunction(@NotNull ErlangFile file) {
    for (ErlangFile included : ErlangPsiImplUtil.getIncludedFiles(file)) {
      for (PsiElement c = included.getFirstChild(); c != null; c = c.getNextSibling()) {
        ProgressManager.checkCanceled();
        if (c instanceof PsiWhiteSpace || c instanceof PsiComment) continue;
        PsiElement leaf = PsiTreeUtil.firstChild(c);
        if (c instanceof PsiErrorElement || leaf != null && "?".equals(leaf.getText())) return true;
      }
    }
    return false;
  }
}
