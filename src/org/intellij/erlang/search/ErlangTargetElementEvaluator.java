/*
 * Copyright 2012-2015 Sergey Ignatov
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

package org.intellij.erlang.search;

import com.intellij.codeInsight.TargetElementEvaluatorEx;
import com.intellij.codeInsight.TargetElementEvaluatorEx2;
import com.intellij.codeInsight.TargetElementUtil;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiReference;
import com.intellij.psi.impl.source.resolve.reference.impl.PsiMultiReference;
import com.intellij.psi.util.PsiUtilCore;
import org.intellij.erlang.ErlangTypes;
import org.intellij.erlang.macrolayer.ErlangMacroLayer;
import org.intellij.erlang.psi.ErlangQAtom;
import org.intellij.erlang.psi.impl.ErlangBareMacroReference;
import org.intellij.erlang.psi.impl.ErlangMacroResolve;
import org.intellij.erlang.psi.impl.ErlangMacrosReferenceImpl;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

public class ErlangTargetElementEvaluator extends TargetElementEvaluatorEx2 implements TargetElementEvaluatorEx {
  /**
   * The name that a macro makes is its own declaration, so the identifier highlighting with
   * the caret on it (the argument of {@code ?HGEN(hfoo).}, a name in a {@code -define} body) paints it and its uses.
   * The name of a second or later clause of a function names that function, as the name of its first clause does (#2094).
   */
  @Override
  public @Nullable PsiElement getNamedElement(@NotNull PsiElement element) {
    if (ErlangMacroLayer.isMadeNameDeclaration(element)) return element;
    return PsiUtilCore.getElementType(element) == ErlangTypes.ERL_ATOM_NAME ? ErlangPsiImplUtil.getFunctionOfLaterClauseName(element) : null;
  }

  @Override
  public boolean isIdentifierPart(@NotNull PsiFile element, @NotNull CharSequence text, int offset) {
    return false;
  }

  @Override
  public boolean includeSelfInGotoImplementation(@NotNull PsiElement element) {
    return false;
  }

  @Nullable
  @Override
  public PsiElement getElementByReference(@NotNull PsiReference ref, int flags) {
    if ((flags & TargetElementUtil.ELEMENT_NAME_ACCEPTED) == 0) return null;
    // a macro with several possible definitions (conditional branches) has no single target, so go to declaration
    // (which does not accept the name) offers them all; rename (which does) starts from the first, and renames the
    // other branches' definitions too (ErlangRenameMacroProcessor). At a use the platform hands over a multi-reference
    // (the macro and, for ?F(...), the call; with the layer off, the use and its name): the macro reference inside it.
    for (PsiReference r : ref instanceof PsiMultiReference multi ? multi.getReferences() : new PsiReference[]{ref}) {
      if (r instanceof ErlangMacrosReferenceImpl || r instanceof ErlangBareMacroReference) {
        PsiElement first = ErlangMacroResolve.firstTarget(r);
        if (first != null) return first;
      }
    }
    PsiElement element = ref.getElement();
    // a bare atom in a type: the platform joins the atom's reference and the type reference of the type_ref around it
    // into one multi-reference whose element is the type_ref (#1992); the atom is the target, as it is in a body
    if (!(element instanceof ErlangQAtom) && ref instanceof PsiMultiReference multi) {
      for (PsiReference r : multi.getReferences()) {
        if (r.getElement() instanceof ErlangQAtom atom && ErlangPsiImplUtil.standaloneAtom(atom)) {
          element = atom;
          break;
        }
      }
    }
    if (!(element instanceof ErlangQAtom q) || ref.resolve() != null) return null;
    // the argument of ?TEST(big_order, ...) that makes a function name: its leaf is the declaration (#1484); for a
    // quoted name, ?TEST('big order', ...), the atom name leaf inside the quotes (#1820)
    PsiElement leaf = q.getAtom() != null ? q.getAtom().getAtomName() : null;
    return leaf != null && ErlangMacroLayer.isMadeNameDeclaration(leaf) ? leaf : element;
  }
}
