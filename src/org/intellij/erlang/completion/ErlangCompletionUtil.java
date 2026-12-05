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

package org.intellij.erlang.completion;

import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiPolyVariantReference;
import com.intellij.psi.ResolveResult;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.util.ObjectUtils;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.intellij.erlang.types.ErlType;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

class ErlangCompletionUtil {
  private ErlangCompletionUtil() {
  }

  @NotNull
  static Set<ErlType> expectedArgumentTypes(@NotNull PsiElement elementInCallArgument) {
    ErlangExpression expr = PsiTreeUtil.getParentOfType(elementInCallArgument, ErlangExpression.class);
    ErlangArgumentList argList = ObjectUtils.tryCast(expr != null ? expr.getParent() : null, ErlangArgumentList.class);
    PsiElement argListOwner = argList != null ? argList.getParent() : null;
    ErlangFunctionCallExpression call = ObjectUtils.tryCast(argListOwner, ErlangFunctionCallExpression.class);
    int argIndex = call != null ? ContainerUtil.indexOfIdentity(argList.getExpressionList(), expr) : -1;

    return argIndex != -1 ? expectedArgumentTypes(call, argIndex) : Collections.emptySet();
  }

  static boolean containsType(@NotNull Set<ErlType> typeSet, @NotNull ErlType type) {
    return typeSet.stream().anyMatch(type::isSubtypeOf);
  }

  @NotNull
  private static Set<ErlType> expectedArgumentTypes(@NotNull ErlangFunctionCallExpression call, int argIndex) {
    if (!(call.getReference() instanceof PsiPolyVariantReference reference)) return Collections.emptySet();

    HashSet<ErlType> expectedArgumentTypes = new HashSet<>();
    ResolveResult[] resolveResults = reference.multiResolve(true);

    for (ResolveResult r : resolveResults) {
      ErlangFunction function = ObjectUtils.tryCast(r.getElement(), ErlangFunction.class);
      ErlangSpecification spec = function != null ? function.findSpecification() : null;
      ErlangFunTypeSigs signature = ErlangPsiImplUtil.getSignature(spec);
      List<ErlangTypeSig> sigs = signature != null ? signature.getTypeSigList() : ContainerUtil.emptyList();
      for (ErlangTypeSig sig : sigs) {
        ErlangFunTypeArguments arguments = sig.getFunType().getFunTypeArguments();
        List<ErlangType> types = arguments.getTypeList();
        if (types.size() <= argIndex) continue;
        ErlangType argType = types.get(argIndex);
        collectExpressionTypes(argType, expectedArgumentTypes);
        String varName = bareVariableName(argType);
        if (varName != null) {
          collectConstraintTypes(sig.getTypeSigGuard(), varName, expectedArgumentTypes);
        }
      }
    }

    return expectedArgumentTypes;
  }

  private static void collectConstraintTypes(@Nullable ErlangTypeSigGuard sigGuard, @NotNull String varName, @NotNull Set<ErlType> types) {
    if (sigGuard == null) return;
    for (ErlangTypeGuard guard : sigGuard.getTypeGuardList()) {
      List<ErlangType> guardTypes = guard.getTypeList();
      if (guard.getQAtom() == null) {
        // when A :: integer()
        ErlangType constraint = ContainerUtil.getFirstItem(guardTypes);
        ErlangQVar var = constraint != null ? constraint.getQVar() : null;
        if (var != null && varName.equals(var.getName()) && constraint.getColonColon() != null) {
          collectExpressionTypes(constraint, types);
        }
      }
      else if ("is_subtype".equals(guard.getQAtom().getText()) && guardTypes.size() == 2 &&
               varName.equals(bareVariableName(guardTypes.get(0)))) {
        // when is_subtype(A, integer())
        collectExpressionTypes(guardTypes.get(1), types);
      }
    }
  }

  @Nullable
  private static String bareVariableName(@NotNull ErlangType type) {
    ErlangQVar var = type.getQVar();
    return var != null && type.getColonColon() == null ? var.getName() : null;
  }

  private static void collectExpressionTypes(@NotNull ErlangType type, @NotNull Set<ErlType> types) {
    for (ErlangType childType : PsiTreeUtil.getChildrenOfTypeAsList(type, ErlangType.class)) {
      collectExpressionTypes(childType, types);
    }
    ErlangTypeRef typeRef = type.getTypeRef();
    String key = typeRef != null ? typeRef.getText() : type.getFirstChild().getText();
    ErlType et = ErlType.fromString(key);
    ContainerUtil.addIfNotNull(types, et);
  }
}
