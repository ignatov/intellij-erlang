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

package org.intellij.erlang.rename;

import com.intellij.openapi.editor.Editor;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiFileFactory;
import com.intellij.psi.PsiReference;
import com.intellij.psi.ResolveResult;
import com.intellij.psi.search.SearchScope;
import com.intellij.psi.search.searches.ReferencesSearch;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.refactoring.listeners.RefactoringElementListener;
import com.intellij.refactoring.rename.RenamePsiElementProcessor;
import com.intellij.refactoring.rename.UnresolvableCollisionUsageInfo;
import com.intellij.usageView.UsageInfo;
import com.intellij.util.IncorrectOperationException;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.ErlangLanguage;
import org.intellij.erlang.macrolayer.ErlangMacroLayer;
import org.intellij.erlang.console.ErlangConsoleView;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.ErlangIfClause;
import org.intellij.erlang.psi.ErlangQVar;
import org.intellij.erlang.psi.ErlangTryClause;
import org.intellij.erlang.psi.ErlangTypeSig;
import org.intellij.erlang.psi.impl.ErlangElementFactory;
import org.intellij.erlang.psi.impl.ErlangVariableReferenceImpl;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.ArrayList;
import java.util.Collection;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;

public class ErlangRenameVariableProcessor extends RenamePsiElementProcessor {
  @Override
  public boolean canProcessElement(@NotNull PsiElement element) {
    return element instanceof ErlangQVar;
  }

  /** A free variable of a header macro body is renamed as from its uses (in the header and its includers). */
  @Override
  public @Nullable PsiElement substituteElementToRename(@NotNull PsiElement element, @Nullable Editor editor) {
    PsiElement target = ErlangMacroLayer.renameTargetOfMacroToken(element);
    if (target == null) ErlangRenameAtomProcessor.refuseUntilTheMacroLayerIsReady(element, editor);
    return target;
  }

  /**
   * A use that only a macro binds, taken as the target before the copy of the file was there (#2105), is renamed with
   * the binding that the layer gives it now and the binding's other uses.
   */
  @Override
  public @NotNull Collection<PsiReference> findReferences(@NotNull PsiElement element, @NotNull SearchScope searchScope,
                                                          boolean searchInCommentsAndStrings) {
    Collection<PsiReference> refs = super.findReferences(element, searchScope, searchInCommentsAndStrings);
    ErlangQVar binding = element instanceof ErlangQVar v ? ErlangMacroLayer.argumentBindingByMacro(v) : null;
    PsiReference own = binding == null ? null : binding.getReference();
    if (own == null) return refs;
    List<PsiReference> all = new ArrayList<>(refs);
    all.add(own);
    // the binding's own scope: a binding in a -define body is seen by every use of the macro (#2146)
    for (PsiReference r : ReferencesSearch.search(binding, searchScope.union(binding.getUseScope())).findAll()) {
      if (r.getElement() != element && r.getElement() != binding && !all.contains(r)) all.add(r);
    }
    return all;
  }

  /**
   * A variable of the new name that the renamed one would merge with, and the macro layer's collisions of a variable rename
   * (see {@link ErlangMacroLayerRenameProcessor#variableRenameCollisions}).
   */
  @Override
  public void findCollisions(@NotNull PsiElement element, @NotNull String newName, @NotNull Map<? extends PsiElement, String> allRenames,
                             @NotNull List<UsageInfo> result) {
    super.findCollisions(element, newName, allRenames, result);
    if (element instanceof ErlangQVar var) existingVariableCollisions(var, newName, result);
    ErlangMacroLayerRenameProcessor.variableRenameCollisions(element, newName, result);
  }

  /**
   * The variables of the new name in the form of the renamed one that, in a copy of the file with the rename done,
   * resolve to a renamed occurrence, or that a renamed occurrence resolves to: the rename would merge the two variables (#2154).
   */
  private static void existingVariableCollisions(@NotNull ErlangQVar var, @NotNull String newName, @NotNull List<UsageInfo> result) {
    String oldName = var.getText();
    PsiFile file = var.getContainingFile();
    // _ never binds, so a rename to it merges nothing
    if (newName.equals(oldName) || newName.equals("_") || !(file instanceof ErlangFile) || ErlangConsoleView.isConsoleVariable(var)) return;
    PsiElement form = var;
    while (form.getParent() != null && !(form.getParent() instanceof PsiFile)) form = form.getParent();
    TreeSet<Integer> renamed = new TreeSet<>();
    renamed.add(var.getTextRange().getStartOffset());
    for (UsageInfo usage : result) {
      if (usage instanceof UnresolvableCollisionUsageInfo || !(usage.getElement() instanceof ErlangQVar v)) continue;
      if (v.getContainingFile() == file && v.getText().equals(oldName)) renamed.add(v.getTextRange().getStartOffset());
    }
    List<ErlangQVar> existing = new ArrayList<>();
    for (ErlangQVar v : PsiTreeUtil.findChildrenOfType(form, ErlangQVar.class)) {
      if (v.getText().equals(newName)) existing.add(v);
    }
    if (existing.isEmpty()) return;

    StringBuilder text = new StringBuilder(file.getText());
    for (int offset : renamed.descendingSet()) text.replace(offset, offset + oldName.length(), newName);
    PsiFile copy = PsiFileFactory.getInstance(file.getProject())
      .createFileFromText(file.getName(), ErlangLanguage.INSTANCE, text, false, false);
    int delta = newName.length() - oldName.length();
    Set<ErlangQVar> renamedInCopy = new HashSet<>();
    for (int offset : renamed) {
      ContainerUtil.addIfNotNull(renamedInCopy, qVarAt(copy, offset + delta * renamed.headSet(offset).size()));
    }
    Map<ErlangQVar, ErlangQVar> existingInCopy = new HashMap<>();
    for (ErlangQVar v : existing) {
      int offset = v.getTextRange().getStartOffset();
      ErlangQVar c = qVarAt(copy, offset + delta * renamed.headSet(offset).size());
      if (c != null && !renamedInCopy.contains(c)) existingInCopy.put(c, v);
    }

    Set<ErlangQVar> merged = new LinkedHashSet<>();
    // a pair in sibling clauses is two variables, but the clause of the one that resolves can hold a variable of the other kind
    for (ErlangQVar r : renamedInCopy) {
      for (PsiElement target : resolveOnMaster(r)) {
        ErlangQVar v = existingInCopy.get(target);
        if (v == null) continue;
        PsiElement clause = siblingClauseOf(r, target);
        if (clause == null) merged.add(v);
        else for (Map.Entry<ErlangQVar, ErlangQVar> e : existingInCopy.entrySet()) {
          if (PsiTreeUtil.isAncestor(clause, e.getKey(), false)) merged.add(e.getValue());
        }
      }
    }
    for (Map.Entry<ErlangQVar, ErlangQVar> e : existingInCopy.entrySet()) {
      for (PsiElement target : resolveOnMaster(e.getKey())) {
        if (!renamedInCopy.contains(target)) continue;
        PsiElement clause = siblingClauseOf(e.getKey(), target);
        if (clause == null || ContainerUtil.exists(renamedInCopy, r -> PsiTreeUtil.isAncestor(clause, r, false))) merged.add(e.getValue());
      }
    }
    if (merged.isEmpty()) return;
    ErlangFunction function = PsiTreeUtil.getParentOfType(var, ErlangFunction.class);
    String place = function == null ? "" : " in " + function.getName() + "/" + function.getArity();
    ErlangQVar first = merged.iterator().next();
    result.add(ErlangMacroLayerRenameProcessor.collision(first, var, "Variable " + newName + " already exists" + place));
  }

  /**
   * The clause of a, when a and b lie in different clauses of one if, of the catch of one try, or of one overloaded spec:
   * the resolver lets them see each other, but they never bind the same variable. Otherwise null.
   */
  private static @Nullable PsiElement siblingClauseOf(@NotNull PsiElement a, @NotNull PsiElement b) {
    PsiElement common = PsiTreeUtil.findCommonParent(a, b);
    if (common == null) return null;
    PsiElement clauseA = outermostClauseBelow(a, common);
    PsiElement clauseB = outermostClauseBelow(b, common);
    return clauseA != null && clauseB != null && clauseA != clauseB && clauseA.getParent() == clauseB.getParent() ? clauseA : null;
  }

  private static @Nullable PsiElement outermostClauseBelow(@NotNull PsiElement e, @NotNull PsiElement ancestor) {
    PsiElement clause = null;
    for (PsiElement p = e; p != null && p != ancestor; p = p.getParent()) {
      if (p instanceof ErlangIfClause || p instanceof ErlangTryClause || p instanceof ErlangTypeSig) clause = p;
    }
    return clause;
  }

  private static @Nullable ErlangQVar qVarAt(@NotNull PsiFile file, int offset) {
    return PsiTreeUtil.getParentOfType(file.findElementAt(offset), ErlangQVar.class, false);
  }

  private static @NotNull List<PsiElement> resolveOnMaster(@NotNull ErlangQVar var) {
    List<PsiElement> targets = new ArrayList<>();
    if (var.getReference() instanceof ErlangVariableReferenceImpl ref) {
      for (ResolveResult r : ref.multiResolveOnMaster()) ContainerUtil.addIfNotNull(targets, r.getElement());
    }
    return targets;
  }

  @Override
  public void renameElement(@NotNull PsiElement element,
                            @NotNull String newName,
                            UsageInfo @NotNull [] usages,
                            @Nullable RefactoringElementListener listener) throws IncorrectOperationException {
    boolean variableNameIsInvalid;
    try {
      PsiElement qVarFromText = ErlangElementFactory.createQVarFromText(element.getProject(), newName);
      //noinspection ConstantConditions
      variableNameIsInvalid = qVarFromText == null;
    } catch (Exception any) {
      variableNameIsInvalid = true;
    }
    if (variableNameIsInvalid) {
      throw new IncorrectOperationException("Invalid variable name");
    }
    if (ErlangConsoleView.isConsoleVariable(element)) {
      for (UsageInfo usage : usages) {
        PsiReference reference = usage.getReference();
        if (reference != null) reference.handleElementRename(newName);
      }
      return;
    }
    super.renameElement(element, newName, usages, listener);
  }
}
