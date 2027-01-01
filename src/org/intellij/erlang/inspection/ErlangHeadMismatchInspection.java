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

import com.intellij.codeInspection.*;
import com.intellij.codeInspection.util.IntentionFamilyName;
import com.intellij.codeInspection.util.IntentionName;
import com.intellij.openapi.project.DumbAware;
import com.intellij.openapi.project.DumbService;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.util.TextRange;
import com.intellij.psi.PsiComment;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiWhiteSpace;
import com.intellij.psi.SyntaxTraverser;
import com.intellij.psi.tree.IElementType;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.psi.util.PsiUtilCore;
import org.intellij.erlang.ErlangTypes;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.psi.impl.ErlangElementFactory;
import org.intellij.erlang.psi.impl.ErlangMacroResolve;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.intellij.erlang.statistics.ErlangUsageCounters;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.ArrayDeque;
import java.util.Collection;
import java.util.Collections;
import java.util.List;
import java.util.Objects;

public class ErlangHeadMismatchInspection extends ErlangInspectionBase implements DumbAware {
  @NotNull
  @Override
  protected ErlangVisitor buildErlangVisitor(@NotNull final ProblemsHolder holder, @NotNull LocalInspectionToolSession session) {
    return new ErlangVisitor() {
      @Override
      public void visitFunction(@NotNull ErlangFunction function) {
        checkFunction(function, holder);
      }

      @Override
      public void visitFunExpression(@NotNull ErlangFunExpression funExpression) {
        checkFunExpression(funExpression, holder);
      }
    };
  }

  private static void checkFunction(ErlangFunction function, ProblemsHolder problemsHolder) {
    String functionName = function.getName();
    List<ErlangFunctionClause> clauses = function.getFunctionClauseList();
    if (clauses.size() <= 1) return;
    for (ErlangFunctionClause clause : clauses) {
      ErlangQAtom clauseHead = clause.getQAtom();
      if (clauseHead.getMacros() != null) return;
      String clauseSignature = ErlangPsiImplUtil.createFunctionClausePresentation(clause);
      String functionSignature = ErlangPsiImplUtil.createFunctionPresentation(function);

      if (!functionSignature.equals(clauseSignature)) {
        registerProblem(problemsHolder, clauseHead, "Head mismatch: should be '" + functionSignature + "'",
          new RenameFunctionClauseHeadQuickFix(functionName));
      }
    }
  }

  private static void checkFunExpression(ErlangFunExpression funExpression, ProblemsHolder problemsHolder) {
    ErlangFunClauses funClauses = funExpression.getFunClauses();
    List<ErlangFunClause> funClauseList = funClauses != null ? funClauses.getFunClauseList() : Collections.emptyList();
    if (funClauseList.size() <= 1) return;
    ErlangFunClause firstClause = funClauseList.getFirst();
    String firstClauseName = getFunExpressionClauseName(firstClause);
    Integer firstClauseArity = getEffectiveArity(firstClause);
    for (ErlangFunClause funClause : funClauseList) {
      String funClauseName = getFunExpressionClauseName(funClause);
      if (!Objects.equals(firstClauseName, funClauseName)) {
        String problemDescription = firstClauseName == null ?
          "Head mismatch: named clause in an unnamed fun expression" :
          funClauseName == null ?
            "Head mismatch: unnamed clause in a named fun expression" :
            "Head mismatch: should be '" + firstClauseName + "'";
        PsiElement elementForRange = funClauseName != null ? funClause.getArgumentDefinition() : funClause.getArgumentDefinitionList();
        if (elementForRange != null) {
          TextRange range = TextRange.create(elementForRange.getStartOffsetInParent(),
            elementForRange.getStartOffsetInParent() + elementForRange.getTextLength());
          registerProblem(problemsHolder, funClause, problemDescription, range, null, new ChangeFunExpressionNameQuickFix(firstClauseName));
        }
      }
      else if (funClause != firstClause && firstClauseArity != null) {
        Integer funClauseArity = getEffectiveArity(funClause);
        if (funClauseArity != null && !funClauseArity.equals(firstClauseArity)) {
          ErlangArgumentDefinitionList arguments = funClause.getArgumentDefinitionList();
          TextRange range = TextRange.create(0, arguments.getStartOffsetInParent() + arguments.getTextLength());
          registerProblem(problemsHolder, funClause,
            "Head mismatch: should have arity " + firstClauseArity, range, null);
        }
      }
    }
  }

  @Nullable
  private static Integer getEffectiveArity(@NotNull ErlangFunClause clause) {
    List<ErlangArgumentDefinition> args = clause.getArgumentDefinitionList().getArgumentDefinitionList();
    int totalArity = 0;
    for (ErlangArgumentDefinition arg : args) {
      Collection<ErlangMacros> allMacros = PsiTreeUtil.findChildrenOfType(arg, ErlangMacros.class);
      if (allMacros.isEmpty()) {
        totalArity++;
        continue;
      }
      List<ErlangMacros> topLevelMacros = collectTopLevelMacros(arg);
      for (ErlangMacros macro : allMacros) {
        if (!topLevelMacros.contains(macro) && resolveMacroArity(macro) == null) {
          return null;
        }
      }
      if (topLevelMacros.isEmpty()) {
        totalArity++;
        continue;
      }
      if (topLevelMacros.size() == 1 && isSoleMacroArgument(arg, topLevelMacros.getFirst())) {
        Integer macroArity = resolveMacroArity(topLevelMacros.getFirst());
        if (macroArity == null) return null;
        if (macroArity == 0) {
          return args.size() == 1 ? 0 : null;
        }
        totalArity += macroArity;
      }
      else {
        int argArity = 1;
        for (ErlangMacros macro : topLevelMacros) {
          Integer macroArity = resolveMacroArity(macro);
          if (macroArity == null || macroArity == 0) return null;
          argArity += macroArity - 1;
        }
        totalArity += argArity;
      }
    }
    return totalArity;
  }

  @NotNull
  private static List<ErlangMacros> collectTopLevelMacros(@NotNull PsiElement root) {
    if (PsiTreeUtil.findChildOfType(root, ErlangMacros.class) == null) return Collections.emptyList();
    return SyntaxTraverser.psiTraverser(root)
      .expand(e -> e == root || !isDelimitedContainer(e))
      .traverse()
      .filter(ErlangMacros.class)
      .toList();
  }

  private static boolean isDelimitedContainer(@NotNull PsiElement element) {
    return element instanceof ErlangTupleExpression ||
           element instanceof ErlangListExpression ||
           element instanceof ErlangBinaryExpression ||
           element instanceof ErlangParenthesizedExpression ||
           element instanceof ErlangRecordTuple ||
           element instanceof ErlangMapTuple ||
           element instanceof ErlangArgumentList;
  }

  private static boolean isSoleMacroArgument(@NotNull ErlangArgumentDefinition arg, @NotNull ErlangMacros macro) {
    if (arg.getTextRange().equals(macro.getTextRange())) return true;
    ErlangArgumentList callArgs = getMacroCallArgumentList(macro);
    return callArgs != null && callArgs.getParent() == arg.getExpression();
  }

  @Nullable
  private static ErlangArgumentList getMacroCallArgumentList(@NotNull ErlangMacros macros) {
    PsiElement parent = macros.getParent();
    PsiElement call = parent instanceof ErlangQAtom ? parent.getParent() : parent;
    if (call instanceof ErlangFunctionCallExpression fc) return fc.getArgumentList();
    if (call instanceof ErlangGenericFunctionCallExpression gfc && gfc.getColon() == null) return gfc.getArgumentList();
    return null;
  }

  @Nullable
  private static Integer resolveMacroArity(@NotNull ErlangMacros macros) {
    ErlangMacrosName nameElement = macros.getMacrosName();
    if (nameElement == null) return null;
    PsiElement nameLeaf = ErlangPsiImplUtil.getNameIdentifier(nameElement);
    int callArity = ErlangMacroResolve.arityAfter(nameLeaf);
    if (callArity == ErlangMacroResolve.UNKNOWN) return null;
    if (callArity != ErlangMacroResolve.NO_ARGUMENTS) {
      ErlangArgumentList argList = getMacroCallArgumentList(macros);
      if (argList == null || !collectTopLevelMacros(argList).isEmpty()) return null;
    }
    if (DumbService.isDumb(macros.getProject())) return null;
    if (!(macros.getContainingFile() instanceof ErlangFile file)) return null;
    List<ErlangMacrosDefinition> definitions = ErlangMacroResolve.resolveAll(file, nameLeaf.getText(), callArity, nameElement);
    if (definitions.size() != 1) return null;
    ErlangMacrosDefinition definition = definitions.getFirst();
    if (ErlangMacroResolve.branchState(definition) != ErlangMacroResolve.ACTIVE) return null;
    if (ErlangMacroResolve.arity(definition) != callArity) return null;
    if (PsiTreeUtil.hasErrorElements(definition)) return null;
    ErlangMacrosBody body = definition.getMacrosBody();
    if (body == null) return 0;
    return countExpandedArguments(body);
  }

  @Nullable
  private static Integer countExpandedArguments(@NotNull ErlangMacrosBody body) {
    ArrayDeque<IElementType> expectedClosers = new ArrayDeque<>();
    int commaCount = 0;
    int tokensInCurrentArg = 0;
    for (PsiElement leaf : SyntaxTraverser.psiTraverser(body).traverse().filter(e -> e.getFirstChild() == null)) {
      if (leaf instanceof PsiWhiteSpace || leaf instanceof PsiComment || leaf.getTextLength() == 0) continue;
      IElementType type = PsiUtilCore.getElementType(leaf);
      if (type == ErlangTypes.ERL_QMARK) return null;
      if (type == ErlangTypes.ERL_PAR_LEFT) expectedClosers.push(ErlangTypes.ERL_PAR_RIGHT);
      else if (type == ErlangTypes.ERL_BRACKET_LEFT) expectedClosers.push(ErlangTypes.ERL_BRACKET_RIGHT);
      else if (type == ErlangTypes.ERL_CURLY_LEFT) expectedClosers.push(ErlangTypes.ERL_CURLY_RIGHT);
      else if (type == ErlangTypes.ERL_BIN_START) expectedClosers.push(ErlangTypes.ERL_BIN_END);
      else if (type == ErlangTypes.ERL_PAR_RIGHT || type == ErlangTypes.ERL_BRACKET_RIGHT ||
               type == ErlangTypes.ERL_CURLY_RIGHT || type == ErlangTypes.ERL_BIN_END) {
        if (expectedClosers.isEmpty() || expectedClosers.peek() != type) return null;
        expectedClosers.pop();
      }
      else if (expectedClosers.isEmpty()) {
        if (type == ErlangTypes.ERL_COMMA) {
          if (tokensInCurrentArg == 0) return null;
          commaCount++;
          tokensInCurrentArg = 0;
          continue;
        }
        if (type == ErlangTypes.ERL_SEMI || type == ErlangTypes.ERL_ARROW || type == ErlangTypes.ERL_WHEN) {
          return null;
        }
      }
      tokensInCurrentArg++;
    }
    if (!expectedClosers.isEmpty()) return null;
    if (commaCount == 0 && tokensInCurrentArg == 0) return 0;
    if (tokensInCurrentArg == 0) return null;
    return commaCount + 1;
  }

  @Nullable
  private static String getFunExpressionClauseName(ErlangFunClause clause) {
    ErlangArgumentDefinition argumentDefinition = clause.getArgumentDefinition();
    return argumentDefinition != null ? argumentDefinition.getText() : null;
  }

  private static class RenameFunctionClauseHeadQuickFix implements LocalQuickFix {
    private final String myFunctionName;

    protected RenameFunctionClauseHeadQuickFix(String functionName) {
      myFunctionName = functionName;
    }

    @Override
    public @IntentionName @NotNull String getName() {
      return "Rename clause head";
    }

    @Override
    public @IntentionFamilyName @NotNull String getFamilyName() {
      return getName();
    }

    @Override
    public void applyFix(@NotNull Project project, @NotNull ProblemDescriptor descriptor) {
      ErlangUsageCounters.countQuickFix(project, getClass());
      PsiElement oldHead = descriptor.getPsiElement();
      if (oldHead instanceof ErlangQAtom) {
        ErlangPsiImplUtil.renameQAtom((ErlangQAtom) oldHead, myFunctionName);
      }
    }
  }

  private static class ChangeFunExpressionNameQuickFix implements LocalQuickFix {
    private final String myNewName;

    public ChangeFunExpressionNameQuickFix(@Nullable String newName) {
      myNewName = newName;
    }

    @Override
    public @IntentionName @NotNull String getName() {
      return "Change clause name";
    }

    @Override
    public @IntentionFamilyName @NotNull String getFamilyName() {
      return getName();
    }

    @Override
    public void applyFix(@NotNull Project project, @NotNull ProblemDescriptor descriptor) {
      ErlangUsageCounters.countQuickFix(project, getClass());
      ErlangFunClause funClause = (ErlangFunClause) descriptor.getPsiElement();

      ErlangArgumentDefinition currentName = funClause.getArgumentDefinition();
      if (currentName != null) {
        currentName.delete();
      }

      if (myNewName != null) {
        ErlangArgumentDefinition newName = ErlangElementFactory.createFunExpressionNameFromText(project, myNewName);
        funClause.addBefore(newName, funClause.getFirstChild());
      }
    }
  }
}
