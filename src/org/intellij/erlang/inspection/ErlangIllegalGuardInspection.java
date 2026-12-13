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

package org.intellij.erlang.inspection;

import com.intellij.codeInspection.ProblemsHolder;
import com.intellij.psi.PsiElement;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.util.ObjectUtils;
import org.intellij.erlang.bif.ErlangOperatorTable;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.psi.impl.ErlangMacroResolve;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.List;
import java.util.Set;

public class ErlangIllegalGuardInspection extends ErlangInspectionBase {
  private static final String ERROR = "Illegal guard expression";
  //Source: http://www.erlang.org/doc/man/erlang.html
  private static final Set<String> BIFS_ALLOWED_IN_GUARDS = Set.of(
    "abs/1", "bit_size/1", "binary_part/3",
    "byte_size/1", "binary_part/2", "element/2",
    "float/1", "hd/1", "is_atom/1", "is_binary/1",
    "is_bitstring/1", "is_boolean/1", "is_float/1",
    "is_function/1", "is_function/2", "is_integer/1", "is_integer/3",
    "is_list/1", "is_map/1", "is_number/1",
    "is_pid/1", "is_port/1", "is_record/2",
    "is_record/3", "is_reference/1", "is_tuple/1",
    "length/1", "map_size/1", "node/1",
    "node/0", "round/1", "self/0",
    "size/1", "tl/1", "trunc/1", "tuple_size/1",
    "map_get/2", "is_map_key/2"
  );
  private static final Set<String> BIFS_ALLOWED_IN_GUARDS_SINCE_20 = Set.of("ceil/1", "floor/1");
  private static final Set<String> BIFS_ALLOWED_IN_GUARDS_SINCE_26 = Set.of("min/2", "max/2");

  private static final Set<String> OPERATORS_NOT_ALLOWED_IN_GUARDS = Set.of("'++'/2", "'--'/2", "'!'/2");

  // A guard may call a guard BIF, with or without erlang:, and an operator other than ++, -- and ! as erlang:'+'(..)
  static boolean isGuardBif(@Nullable String moduleName, @NotNull String functionPresentation, @NotNull PsiElement call) {
    if (moduleName == null) return isAllowedInGuard(functionPresentation, call);
    return "erlang".equals(moduleName) &&
           (isAllowedInGuard(functionPresentation, call) ||
            ErlangOperatorTable.canBeInvokedAsFunction(moduleName, functionPresentation) &&
            !OPERATORS_NOT_ALLOWED_IN_GUARDS.contains(functionPresentation));
  }

  @Override
  protected void checkFile(@NotNull ErlangFile file, @NotNull ProblemsHolder holder) {
    for (ErlangFunction function : file.getFunctions()) {
      for (ErlangFunctionClause clause : function.getFunctionClauseList()) {
        ErlangClauseGuard guard = clause.getClauseGuard();
        if (guard != null) {
          guard.accept(new GuardInspector(holder));
        }
        ErlangClauseBody clauseBody = clause.getClauseBody();
        if (clauseBody != null) {
          clauseBody.accept(new GuardDetector(holder));
        }
      }
    }
  }

  private static class GuardDetector extends ErlangRecursiveVisitor {
    private final ProblemsHolder myHolder;

    public GuardDetector(ProblemsHolder holder) {
      this.myHolder = holder;
    }

    @Override
    public void visitClauseGuard(@NotNull ErlangClauseGuard o) {
      ErlangGuard guard = o.getGuard();
      if (guard != null) {
        guard.accept(new GuardInspector(myHolder));
      }
    }

    @Override
    public void visitGuard(@NotNull ErlangGuard o) {
      o.accept(new GuardInspector(myHolder));
    }
  }

  private static class GuardInspector extends ErlangRecursiveVisitor {
    private final ProblemsHolder myHolder;

    public GuardInspector(ProblemsHolder holder) {
      this.myHolder = holder;
    }

    @Override
    public void visitAssignmentExpression(@NotNull ErlangAssignmentExpression o) {
      registerProblem(myHolder, o, ERROR);
    }

    @Override
    public void visitCaseExpression(@NotNull ErlangCaseExpression o) {
      registerProblem(myHolder, o, ERROR);
    }

    @Override
    public void visitReceiveExpression(@NotNull ErlangReceiveExpression o) {
      registerProblem(myHolder, o, ERROR);
    }

    @Override
    public void visitTryExpression(@NotNull ErlangTryExpression o) {
      registerProblem(myHolder, o, ERROR);
    }

    @Override
    public void visitListComprehension(@NotNull ErlangListComprehension o) {
      registerProblem(myHolder, o, ERROR);
    }

    @Override
    public void visitBeginEndExpression(@NotNull ErlangBeginEndExpression o) {
      registerProblem(myHolder, o, ERROR);
    }

    @Override
    public void visitSendExpression(@NotNull ErlangSendExpression o) {
      registerProblem(myHolder, o, ERROR);
    }

    @Override
    public void visitListOpExpression(@NotNull ErlangListOpExpression o) {
      registerProblem(myHolder, o, ERROR);
    }

    @Override
    public void visitCatchExpression(@NotNull ErlangCatchExpression o) {
      registerProblem(myHolder, o, ERROR);
    }

    @Override
    public void visitFunExpression(@NotNull ErlangFunExpression o) {
      registerProblem(myHolder, o, ERROR);
    }

    @Override
    public void visitAnonymousCallExpression(@NotNull ErlangAnonymousCallExpression o) {
      registerProblem(myHolder, o, ERROR);
    }

    @Override
    public void visitIfExpression(@NotNull ErlangIfExpression o) {
      registerProblem(myHolder, o, ERROR);
    }

    @Override
    public void visitGenericFunctionCallExpression(@NotNull ErlangGenericFunctionCallExpression o) {
      registerProblem(myHolder, o, ERROR);
    }

    @Override
    public void visitGlobalFunctionCallExpression(@NotNull ErlangGlobalFunctionCallExpression o) {
      String moduleName = ErlangPsiImplUtil.getName(o.getModuleRef().getQAtom());
      ErlangFunctionCallExpression function = o.getFunctionCallExpression();
      String functionName = function.getName();
      int functionArity = function.getArgumentList().getExpressionList().size();
      String functionPresentation = ErlangPsiImplUtil.createFunctionPresentation(functionName, functionArity);

      if (!"erlang".equals(moduleName)) {
        registerProblem(myHolder, o, ERROR);
      }
      else if (!isGuardBif(moduleName, functionPresentation, o)) {
        registerProblem(myHolder, function, ERROR);
      }
      else {
        function.getArgumentList().accept(this);
      }
    }

    @Override
    public void visitFunctionCallExpression(@NotNull ErlangFunctionCallExpression o) {
      if (o.getQAtom().getMacros() != null) {
        return;
      }
      String functionName = o.getName();
      int functionArity = o.getArgumentList().getExpressionList().size();
      String functionPresentation = ErlangPsiImplUtil.createFunctionPresentation(functionName, functionArity);

      ErlangFile file = (ErlangFile) o.getContainingFile();
      if (isLocalOrImportedFromOtherThanErlang(file, functionName, functionArity)) {
        registerProblem(myHolder, o, "Call to local/imported function " + functionPresentation + " is illegal in guard");
      }
      else if (ErlangPsiImplUtil.isMsTransformPseudoFunctionCall(o, functionName, functionArity)) {
        return;
      }
      else if (isAutoImportOff(file, functionName, functionArity) && !isRecordTest(o) ||
               !isAllowedInGuard(functionPresentation, o)) {
        registerProblem(myHolder, o, ERROR);
      }
      else {
        o.getArgumentList().accept(this);
      }
    }
  }

  static boolean isLocalOrImportedFromOtherThanErlang(@NotNull ErlangFile file, @NotNull String name, int arity) {
    if (file.getFunction(name, arity) != null || isImportedFromOtherThanErlang(file, null, name, arity)) return true;
    for (ErlangFile included : ErlangPsiImplUtil.getIncludedFiles(file)) {
      ErlangFunction function = included.getFunction(name, arity);
      if (function != null && ErlangMacroResolve.isTakenInHeader(file, function) ||
          isImportedFromOtherThanErlang(included, file, name, arity)) {
        return true;
      }
    }
    return false;
  }

  /** With a module, an import of a header counts only in a branch that the module surely takes ({@link ErlangMacroResolve#isTakenInHeader}). */
  private static boolean isImportedFromOtherThanErlang(@NotNull ErlangFile file, @Nullable ErlangFile module, @NotNull String name, int arity) {
    for (ErlangImportFunction importFunction : file.getImportedFunctions()) {
      if (!name.equals(ErlangPsiImplUtil.getName(importFunction)) || arity != ErlangPsiImplUtil.getArity(importFunction)) continue;
      ErlangAttribute attribute = PsiTreeUtil.getParentOfType(importFunction, ErlangAttribute.class);
      if (module != null && (attribute == null || !ErlangMacroResolve.isTakenInHeader(module, attribute))) continue;
      ErlangImportDirective directive = PsiTreeUtil.getParentOfType(importFunction, ErlangImportDirective.class);
      ErlangModuleRef moduleRef = directive != null ? directive.getModuleRef() : null;
      if (moduleRef == null || !"erlang".equals(ErlangPsiImplUtil.getName(moduleRef.getQAtom()))) return true;
    }
    return false;
  }

  // -compile(no_auto_import) leaves a bare call to a BIF undefined unless an -import, of the module or a header,
  // brings it back. A directive in an -ifdef/-ifndef/-if branch may be skipped, so it is not taken into account.
  static boolean isAutoImportOff(@NotNull ErlangFile file, @NotNull String name, int arity) {
    if (!file.isNoAutoImport(name, arity) || !isNoAutoImportOutsideBranches(file, name + "/" + arity)) return false;
    if (file.getImportedFunction(name, arity) != null) return false;
    for (ErlangFile included : ErlangPsiImplUtil.getIncludedFiles(file)) {
      if (included.getImportedFunction(name, arity) != null) return false;
    }
    return true;
  }

  private static boolean isNoAutoImportOutsideBranches(@NotNull ErlangFile file, @NotNull String signature) {
    int depth = 0;
    for (PsiElement child = file.getFirstChild(); child != null; child = child.getNextSibling()) {
      if (!(child instanceof ErlangAttribute attribute)) continue;
      if (attribute.getIfAtomAttribute() != null) {
        depth++;
        continue;
      }
      ErlangAtomAttribute atomAttribute = attribute.getAtomAttribute();
      if (atomAttribute == null) continue;
      switch (atomAttribute.getName()) {
        case "ifdef", "ifndef" -> depth++;
        case "endif" -> depth = Math.max(0, depth - 1);
        case "compile" -> {
          ErlangAttrVal attrVal = atomAttribute.getAttrVal();
          if (depth == 0 && attrVal != null && coversNoAutoImport(attrVal.getExpressionList(), signature)) return true;
        }
        default -> {
        }
      }
    }
    return false;
  }

  private static boolean coversNoAutoImport(@NotNull List<ErlangExpression> options, @NotNull String signature) {
    for (ErlangExpression option : options) {
      if (option instanceof ErlangListExpression list && coversNoAutoImport(list.getExpressionList(), signature)) return true;
      if (option instanceof ErlangMaxExpression atom && "no_auto_import".equals(ErlangPsiImplUtil.getAtomName(atom))) return true;
      if (option instanceof ErlangTupleExpression tuple && tuple.getExpressionList().size() == 2 &&
          tuple.getExpressionList().get(0) instanceof ErlangMaxExpression key &&
          "no_auto_import".equals(ErlangPsiImplUtil.getAtomName(key)) &&
          tuple.getExpressionList().get(1) instanceof ErlangListExpression functions) {
        for (ErlangExpression function : functions.getExpressionList()) {
          if (signature.equals(functionSignature(function))) return true;
        }
      }
    }
    return false;
  }

  @Nullable
  private static String functionSignature(@NotNull ErlangExpression function) {
    if (function instanceof ErlangAtomWithArityExpression atomWithArity) {
      return ErlangPsiImplUtil.createFunctionPresentation(atomWithArity);
    }
    if (function instanceof ErlangTupleExpression tuple && tuple.getExpressionList().size() == 2) {
      String name = ErlangPsiImplUtil.getAtomName(ObjectUtils.tryCast(tuple.getExpressionList().get(0), ErlangMaxExpression.class));
      int arity = ErlangPsiImplUtil.getArity(ObjectUtils.tryCast(tuple.getExpressionList().get(1), ErlangMaxExpression.class));
      if (name != null && arity != -1) return ErlangPsiImplUtil.createFunctionPresentation(name, arity);
    }
    return null;
  }

  // is_record(X, r) with a record name is a record test, which erlc accepts in a guard even under no_auto_import
  static boolean isRecordTest(@NotNull ErlangFunctionCallExpression call) {
    List<ErlangExpression> arguments = call.getArgumentList().getExpressionList();
    if (!"is_record".equals(call.getName()) || arguments.size() != 2) return false;
    ErlangMaxExpression record = ObjectUtils.tryCast(arguments.get(1), ErlangMaxExpression.class);
    return record != null && (record.getQAtom() != null || !record.getMacrosList().isEmpty());
  }

  private static boolean isAllowedInGuard(@NotNull String functionPresentation, @NotNull PsiElement call) {
    if (BIFS_ALLOWED_IN_GUARDS.contains(functionPresentation)) return true;
    ErlangSdkRelease since = BIFS_ALLOWED_IN_GUARDS_SINCE_20.contains(functionPresentation) ? ErlangSdkRelease.V_20_0 :
                             BIFS_ALLOWED_IN_GUARDS_SINCE_26.contains(functionPresentation) ? ErlangSdkRelease.V_26_0 : null;
    return since != null && isAtLeast(ErlangSdkType.getSdkRelease(call), since);
  }

  private static boolean isAtLeast(@Nullable ErlangSdkRelease release, @NotNull ErlangSdkRelease since) {
    return release == null || release.isNewerOrEqualTo(since);
  }
}
