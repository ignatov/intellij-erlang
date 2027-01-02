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

package org.intellij.erlang.psi.impl;

import com.intellij.extapi.psi.ASTWrapperPsiElement;
import com.intellij.lang.ASTNode;
import com.intellij.navigation.ItemPresentation;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiInvalidElementAccessException;
import com.intellij.psi.PsiReference;
import com.intellij.psi.ResolveState;
import com.intellij.psi.impl.PsiManagerEx;
import com.intellij.psi.scope.PsiScopeProcessor;
import com.intellij.usageView.UsageViewUtil;
import org.intellij.erlang.macrolayer.ErlangMacroLayerHosts;
import org.intellij.erlang.macrolayer.ErlangMacroLayerTokenReference;
import org.intellij.erlang.psi.ErlangAnonymousCallExpression;
import org.intellij.erlang.psi.ErlangArgumentList;
import org.intellij.erlang.psi.ErlangColonQualifiedExpression;
import org.intellij.erlang.psi.ErlangCompositeElement;
import org.intellij.erlang.psi.ErlangFakeBinaryExpression;
import org.intellij.erlang.psi.ErlangReceiveExpression;
import org.intellij.erlang.psi.ErlangTryClauses;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import javax.swing.*;
import java.util.ArrayList;
import java.util.List;

public class ErlangCompositeElementImpl extends ASTWrapperPsiElement implements ErlangCompositeElement {
  private volatile PsiManagerEx myManager;

  public ErlangCompositeElementImpl(ASTNode node) {
    super(node);
  }

  /**
   * The manager of an element never changes, so it is remembered. The inherited method walks up every ancestor on each
   * call, and an operator chain such as {@code 1 + 1 + ... + 1} is as deep as it is long: asking it (or the project) for
   * every element of the chain made highlighting quadratic. The walk stops at the first ancestor that knows its manager
   * and tells it to the elements it passed.
   */
  @Override
  public PsiManagerEx getManager() {
    PsiManagerEx manager = myManager;
    if (manager != null) return manager;
    List<ErlangCompositeElementImpl> path = new ArrayList<>();
    PsiElement element = this;
    while (element instanceof ErlangCompositeElementImpl composite && composite.myManager == null) {
      path.add(composite);
      element = composite.getParent();
    }
    if (element == null) throw new PsiInvalidElementAccessException(this);
    manager = (PsiManagerEx) element.getManager();
    if (manager == null) return null;
    for (ErlangCompositeElementImpl composite : path) {
      composite.myManager = manager;
    }
    return manager;
  }

  @Override
  public String toString() {
    return getNode().getElementType().toString();
  }

  /**
   * Also the references of the bare macro uses the element holds ({@link ErlangBareMacroReference}) and of its
   * tokens that have a reference only in the expanded copy ({@link ErlangMacroLayerTokenReference}).
   */
  @Override
  public PsiReference @NotNull [] getReferences() {
    PsiReference[] own = super.getReferences();
    // most elements host nothing: one look-up, without either find
    if (!ErlangMacroLayerHosts.mayHostAny(this)) return own;
    return ErlangMacroLayerTokenReference.append(this, ErlangBareMacroReference.append(this, own));
  }

  @Override
  public boolean processDeclarations(@NotNull PsiScopeProcessor processor, @NotNull ResolveState state, PsiElement lastParent, @NotNull PsiElement place) {
    return processDeclarations(this, processor, state, lastParent, place);
  }

  static boolean processDeclarations(@NotNull PsiElement element, @NotNull PsiScopeProcessor processor, @NotNull ResolveState state, PsiElement lastParent, @NotNull PsiElement place) {
    // the right side of a match is evaluated first, so the left side sees the variables that the right side binds
    if (processor instanceof ErlangVarProcessor && lastParent != null && element instanceof ErlangFakeBinaryExpression match && ErlangVarProcessor.isEvaluatedMatch(match)
        && match.getLeft() == lastParent && match.getRight() != null
        && !ErlangPsiImplUtil.processDeclarationRecursive(match.getRight(), processor, state, true)) return false;
    // a place inside a receive sees none of the variables of its other clauses, so the walk skips them;
    // code after the receive sees variables exported from all of its clauses
    if (element instanceof ErlangReceiveExpression) {
      if (lastParent != null) {
        if (processor instanceof ErlangVarProcessor) return processor.execute(element, state);
      }
      else {
        if (!processor.execute(element, state)) return false;
        boolean result = true;
        for (PsiElement child = element.getLastChild(); child != null; child = child.getPrevSibling()) {
          if (child instanceof ErlangCompositeElement) {
            result &= child.processDeclarations(processor, state, null, place);
          }
        }
        return result;
      }
    }
    // call arguments are evaluated independently: an argument does not see variables bound in sibling arguments
    // except for parallel bindings that constrain the same variable, while code after the call sees bindings from all arguments
    if (element instanceof ErlangArgumentList args && ErlangPsiImplUtil.isCallArgumentList(args)) {
      if (lastParent != null) {
        if (!(processor instanceof ErlangVarProcessor && ErlangPsiImplUtil.isParallelBinding(place, args))) {
          return processor.execute(element, state);
        }
      }
      else {
        if (!processor.execute(element, state)) return false;
        boolean result = true;
        for (PsiElement child = args.getLastChild(); child != null; child = child.getPrevSibling()) {
          if (child instanceof ErlangCompositeElement) {
            result &= child.processDeclarations(processor, state, null, place);
          }
        }
        return result;
      }
    }
    // an anonymous or colon-qualified call evaluates its callee and arguments independently,
    // and non-short-circuiting binary operators evaluate their operands independently
    if (lastParent != null
        && (element instanceof ErlangAnonymousCallExpression
            || element instanceof ErlangColonQualifiedExpression
            || ErlangPsiImplUtil.isIndependentBinaryExpression(element))
        && !(processor instanceof ErlangVarProcessor && ErlangPsiImplUtil.isParallelBinding(place, element))) {
      return processor.execute(element, state);
    }
    // catch clauses of a try expression do not share variables with each other or with code outside the catch
    if (element instanceof ErlangTryClauses) return processor.execute(element, state);
    return processor.execute(element, state) && ResolveUtil.processChildren(element, processor, state, lastParent, place);
  }

  @Override
  public ItemPresentation getPresentation() {
    final String text = UsageViewUtil.createNodeText(this);
    return new ItemPresentation() {
      @NotNull
      @Override
      public String getPresentableText() {
        return text;
      }

      @NotNull
      @Override
      public String getLocationString() {
        return getContainingFile().getName();
      }

      @Nullable
      @Override
      public Icon getIcon(boolean b) {
        return ErlangCompositeElementImpl.this.getIcon(0);
      }
    };
  }
}
