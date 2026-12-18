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

package org.intellij.erlang.psi.impl;

import com.intellij.openapi.progress.ProgressManager;
import com.intellij.openapi.util.Key;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.ResolveState;
import com.intellij.psi.scope.PsiScopeProcessor;
import com.intellij.psi.util.CachedValueProvider;
import com.intellij.psi.util.CachedValuesManager;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.util.SmartList;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.psi.*;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.ArrayDeque;
import java.util.Deque;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

import static org.intellij.erlang.psi.impl.ErlangPsiImplUtil.*;

public class ErlangVarProcessor implements PsiScopeProcessor {
  public static final Key<Map<String, ErlangQVar>> ERLANG_VARIABLE_CONTEXT = Key.create("ERLANG_VARIABLE_CONTEXT");
  private final List<ErlangQVar> myVarList = new SmartList<>();
  private final String myRequestedName;
  private final PsiElement myOrigin;
  // the earlier bindings of the variables of the file met so far; null when the processor collects only the variables it meets
  @Nullable private final Map<ErlangQVar, List<ErlangQVar>> myEarlierBindings;

  public ErlangVarProcessor(String requestedName, PsiElement origin) {
    this(requestedName, origin, getEarlierBindingsOfFile(origin));
  }

  private ErlangVarProcessor(String requestedName, PsiElement origin, @Nullable Map<ErlangQVar, List<ErlangQVar>> earlierBindings) {
    myRequestedName = requestedName;
    myOrigin = origin;
    myEarlierBindings = earlierBindings;
  }

  @Override
  public boolean execute(@NotNull PsiElement psiElement, @NotNull ResolveState resolveState) {
    Map<String, ErlangQVar> variableContext = psiElement.getContainingFile().getOriginalFile().getUserData(ERLANG_VARIABLE_CONTEXT);
    if (variableContext != null) {
      ContainerUtil.addIfNotNull(myVarList, variableContext.get(myRequestedName));
      return true;
    }

    if (!(psiElement instanceof ErlangQVar)) return true;
    if (!psiElement.getText().equals(myRequestedName)) return true;
    if (psiElement.equals(myOrigin)) return true;
    if (isNamedFunDeclaration(myOrigin)) return true;
    if (isBinaryWidthExpression(myOrigin)) {
      // a segment size in a pattern is a use: it refers to an earlier segment of its own binary
      // or to a variable bound before the pattern, never to another variable of the same pattern
      PsiElement pattern = getPattern(myOrigin);
      if (pattern != null && PsiTreeUtil.isAncestor(pattern, psiElement, false)) {
        // the outermost binary of the pattern around the size, so that a binary nested in the size sees the segments before it
        ErlangBinaryExpression binary = null;
        for (PsiElement e = myOrigin; e != null; e = e.getParent()) {
          if (e instanceof ErlangBinaryExpression b) binary = b;
          if (e == pattern) break;
        }
        if (!PsiTreeUtil.isAncestor(binary, psiElement, false) || psiElement.getTextOffset() > myOrigin.getTextOffset()) return true;
      }
    }
    else if (inMapPatternKey(myOrigin)) {
      // a map key in a pattern is a use of a variable bound before the pattern, never of a variable of the same pattern
      PsiElement pattern = getPattern(myOrigin);
      if (pattern != null && PsiTreeUtil.isAncestor(pattern, psiElement, false)) return true;
    }
    else if (inFunArgList(myOrigin)) {
      ErlangArgumentDefinitionList originArgList = PsiTreeUtil.getParentOfType(myOrigin, ErlangArgumentDefinitionList.class);
      boolean inOriginArgList = PsiTreeUtil.isAncestor(originArgList, psiElement, false);
      // a variable in a fun head shadows outer variables and matches only an earlier occurrence in the same head
      if (!inOriginArgList || psiElement.getTextOffset() > myOrigin.getTextOffset()) return true;
    }
    
    ErlangFunctionClause functionClause = PsiTreeUtil.getTopmostParentOfType(myOrigin, ErlangFunctionClause.class);
    ErlangSpecification spec = PsiTreeUtil.getTopmostParentOfType(myOrigin, ErlangSpecification.class);
    ErlangMacrosDefinition macroDefinition = PsiTreeUtil.getTopmostParentOfType(myOrigin, ErlangMacrosDefinition.class);
    ErlangRecordDefinition recordDefinition = PsiTreeUtil.getTopmostParentOfType(myOrigin, ErlangRecordDefinition.class);

    boolean inSpecification = PsiTreeUtil.isAncestor(spec, psiElement, false);
    boolean inDefinition = inArgumentDefinition(psiElement);
    boolean inFunctionClause = PsiTreeUtil.isAncestor(functionClause, psiElement, false);
    boolean inAssignment = inLeftPartOfAssignment(psiElement);
    boolean inDefinitionOrAssignment = inDefinition || inAssignment;
    boolean inFunction = inFunctionClause && inDefinitionOrAssignment;
    boolean inMacroDefinition = PsiTreeUtil.isAncestor(macroDefinition, psiElement, false) && inDefinitionOrAssignment;
    // a fun in a record field default binds its variables like a fun in a function
    boolean inRecordDefinition = PsiTreeUtil.isAncestor(recordDefinition, psiElement, false) && inDefinitionOrAssignment;
    
    if (isBinaryWidthExpression(psiElement) || inMapPatternKey(psiElement)) return true;
    
    if (inFunction || inModule(psiElement) || inSpecification || inMacroDefinition || inRecordDefinition) {
      boolean inArgumentList = inArgumentList(psiElement);
      boolean inArgumentListBeforeAssignment =
        PsiTreeUtil.getParentOfType(psiElement, ErlangArgumentList.class, ErlangAssignmentExpression.class,
                                    ErlangMaybeMatchExpression.class) instanceof ErlangArgumentList;
      if (inArgumentList && inArgumentListBeforeAssignment && !inDefinitionBeforeArgumentList(psiElement)) return true;
      if (inDifferentCrClauses(psiElement)) return true;
      if (hasNarrowerParentScope(psiElement)) return true;
      if (boundInOwnOrLaterQualifier(psiElement)) return true;
      if (outsideOwnGeneratorPattern(psiElement)) return true;
      if (boundAfterOrigin(psiElement)) return true;
      // put all possible variables to list
      ErlangQVar var = (ErlangQVar) psiElement;
      // the right side of the origin's own match lies after the origin, but a variable there can match a binding before the match
      List<ErlangQVar> found = inRightSideOfOriginMatch(var) ? getEarlierBindings(var, myEarlierBindings != null ? myEarlierBindings : getEarlierBindingsOfFile(var))
                               // a later variable, like a clause pattern in a filter seen from the result of a comprehension,
                               // stands for its own earlier binding, like the generator variable that it matches
                               : myEarlierBindings == null ? List.of(var) : getEarlierBindings(var, myEarlierBindings);
      for (ErlangQVar v : found) {
        if (!myVarList.contains(v)) myVarList.add(v);
      }
      return false;
    }

    return true;
  }

  // the earlier bindings of a variable depend only on the file, so all resolves in the file share them until the file changes
  @NotNull
  private static Map<ErlangQVar, List<ErlangQVar>> getEarlierBindingsOfFile(@NotNull PsiElement origin) {
    PsiFile file = origin.getContainingFile();
    if (file == null) return new HashMap<>();
    return CachedValuesManager.getCachedValue(file, () -> CachedValueProvider.Result.create(new ConcurrentHashMap<>(), file));
  }

  // a variable that matches an earlier binding, like X in `X = 1, case X = g() of ...`, is not a binding itself.
  // Only earlier variables are followed, so the lookup always moves towards the start of the file and terminates.
  // The lookup is iterative and remembers the answer for every variable, so each variable is resolved once per version of the file.
  @NotNull
  private static List<ErlangQVar> getEarlierBindings(@NotNull ErlangQVar var, @NotNull Map<ErlangQVar, List<ErlangQVar>> earlierBindings) {
    Map<ErlangQVar, List<ErlangQVar>> candidates = new HashMap<>();
    Deque<ErlangQVar> stack = new ArrayDeque<>();
    stack.push(var);
    while (!stack.isEmpty()) {
      ProgressManager.checkCanceled();
      ErlangQVar top = stack.peek();
      if (earlierBindings.containsKey(top)) {
        stack.pop();
        continue;
      }
      List<ErlangQVar> earlier = candidates.computeIfAbsent(top, ErlangVarProcessor::getEarlierCandidates);
      boolean ready = true;
      for (ErlangQVar candidate : earlier) {
        if (!earlierBindings.containsKey(candidate)) {
          stack.push(candidate);
          ready = false;
        }
      }
      if (!ready) continue;
      Set<ErlangQVar> bindings = new LinkedHashSet<>();
      for (ErlangQVar candidate : earlier) {
        bindings.addAll(earlierBindings.get(candidate));
      }
      earlierBindings.put(top, bindings.isEmpty() ? List.of(top) : List.copyOf(bindings));
      stack.pop();
    }
    return earlierBindings.get(var);
  }

  // the variables before var that a resolve of var meets, without following them further
  @NotNull
  private static List<ErlangQVar> getEarlierCandidates(@NotNull ErlangQVar var) {
    int offset = var.getTextOffset();
    List<ErlangQVar> result = new SmartList<>();
    for (ErlangQVar candidate : ErlangVariableReferenceImpl.processVariables(var, new ErlangVarProcessor(var.getText(), var, null))) {
      if (candidate.getTextOffset() < offset && !result.contains(candidate)) result.add(candidate);
    }
    return result;
  }

  // the name in the first clause of a named fun declares a new variable that shadows any outer one
  private static boolean isNamedFunDeclaration(@NotNull PsiElement psiElement) {
    ErlangArgumentDefinition definition = PsiTreeUtil.getParentOfType(psiElement, ErlangArgumentDefinition.class);
    return definition != null
           && definition.getParent() instanceof ErlangFunClause clause
           && clause.getArgumentDefinition() == definition
           && PsiTreeUtil.getPrevSiblingOfType(clause, ErlangFunClause.class) == null;
  }

  // the whole pattern that psiElement is in: the head of a function or fun, the pattern of a clause or a generator,
  // or the left side of a match; null outside patterns
  @Nullable
  public static PsiElement getPattern(@NotNull PsiElement psiElement) {
    for (PsiElement child = psiElement, parent = psiElement.getParent();
         parent != null && !(parent instanceof ErlangClauseBody) && !(parent instanceof PsiFile);
         child = parent, parent = parent.getParent()) {
      if (parent instanceof ErlangArgumentDefinition) {
        return parent.getParent() instanceof ErlangArgumentDefinitionList ? parent.getParent() : parent;
      }
      if (parent instanceof ErlangFakeBinaryExpression match && isEvaluatedMatch(match) && match.getLeft() == child) return child;
    }
    return null;
  }

  private static boolean inFunArgList(PsiElement psiElement) {
    ErlangArgumentDefinitionList list = PsiTreeUtil.getParentOfType(psiElement, ErlangArgumentDefinitionList.class);
    return list != null && list.getParent() instanceof ErlangFunClause;
  }

  private boolean hasNarrowerParentScope(PsiElement psiElement) {
    PsiElement current = psiElement;
    while (true) {
      ErlangCompositeElement narrowestParentScopeOwner = PsiTreeUtil.getParentOfType(current,
                                                                                     ErlangCrClause.class,
                                                                                     ErlangIfClause.class,
                                                                                     ErlangAfterClauseBody.class,
                                                                                     ErlangTryClause.class,
                                                                                     ErlangFunClause.class,
                                                                                     ErlangFunctionClause.class,
                                                                                     ErlangListComprehension.class,
                                                                                     ErlangCatchExpression.class,
                                                                                     ErlangTryExpression.class,
                                                                                     ErlangMaybeExpression.class,
                                                                                     ErlangAndalsoExpression.class,
                                                                                     ErlangOrelseExpression.class);
      if (narrowestParentScopeOwner == null) return false;
      if (narrowestParentScopeOwner instanceof ErlangFunClause funClause) {
        ErlangArgumentDefinition funName = PsiTreeUtil.getParentOfType(psiElement, ErlangArgumentDefinition.class);
        if (funName != null && funClause.getArgumentDefinition() == funName) {
          // the name of a named fun is declared by its first clause only and is visible only inside that fun
          if (PsiTreeUtil.getPrevSiblingOfType(funClause, ErlangFunClause.class) != null) return true;
          ErlangFunExpression funExpression = PsiTreeUtil.getParentOfType(funClause, ErlangFunExpression.class);
          return !PsiTreeUtil.isAncestor(funExpression, myOrigin, false);
        }
      }
      if (narrowestParentScopeOwner instanceof ErlangAndalsoExpression || narrowestParentScopeOwner instanceof ErlangOrelseExpression) {
        ErlangExpression right = ((ErlangFakeBinaryExpression) narrowestParentScopeOwner).getRight();
        if (right != null && PsiTreeUtil.isAncestor(right, current, false) && !PsiTreeUtil.isAncestor(right, myOrigin, false)) {
          return true;
        }
        current = narrowestParentScopeOwner;
        continue;
      }
      PsiElement clauseOwner = narrowestParentScopeOwner.getParent();
      PsiElement branchScope = null;
      if (narrowestParentScopeOwner instanceof ErlangCrClause
          && (clauseOwner instanceof ErlangCaseExpression || clauseOwner instanceof ErlangReceiveExpression)
          || narrowestParentScopeOwner instanceof ErlangIfClause && clauseOwner instanceof ErlangIfExpression) {
        branchScope = narrowestParentScopeOwner;
      }
      else if (narrowestParentScopeOwner instanceof ErlangAfterClauseBody afterClause && clauseOwner instanceof ErlangReceiveExpression) {
        ErlangClauseBody afterBody = afterClause.getClauseBody();
        if (afterBody != null && PsiTreeUtil.isAncestor(afterBody, current, false)) {
          branchScope = afterBody;
        }
        else {
          current = clauseOwner;
          continue;
        }
      }
      if (branchScope != null) {
        // inside a case, receive, or if, only the branch itself sees its bindings; outside it, they are exported only if bound in every branch
        if (PsiTreeUtil.isAncestor(clauseOwner, myOrigin, false)) {
          return !PsiTreeUtil.isAncestor(branchScope, myOrigin, false);
        }
        if (!isBoundInAllBranches(clauseOwner, myRequestedName) || !isSequentialBefore(clauseOwner, myOrigin)) return true;
        current = clauseOwner;
        continue;
      }
      return !PsiTreeUtil.isAncestor(narrowestParentScopeOwner, myOrigin, false);
    }
  }

  private static boolean isSequentialBefore(@NotNull PsiElement bindingExpr, @NotNull PsiElement origin) {
    PsiElement common = PsiTreeUtil.findCommonParent(bindingExpr, origin);
    if (common instanceof ErlangClauseBody || common instanceof ErlangBeginEndBody
        || common instanceof ErlangTryExpressionsClause || common instanceof ErlangMaybeMatchExprs
        || common instanceof ErlangListComprehension) {
      return true;
    }
    if (common instanceof ErlangAndalsoExpression || common instanceof ErlangOrelseExpression) {
      ErlangFakeBinaryExpression expr = (ErlangFakeBinaryExpression) common;
      return PsiTreeUtil.isAncestor(expr.getLeft(), bindingExpr, false) && PsiTreeUtil.isAncestor(expr.getRight(), origin, false);
    }
    if (common instanceof ErlangFakeBinaryExpression match && isEvaluatedMatch(match)) {
      return PsiTreeUtil.isAncestor(match.getRight(), bindingExpr, false) && PsiTreeUtil.isAncestor(match.getLeft(), origin, false);
    }
    if (common instanceof ErlangCaseExpression caseExpr) {
      return PsiTreeUtil.isAncestor(caseExpr.getExpression(), bindingExpr, false);
    }
    if (common instanceof ErlangTryExpression tryExpr) {
      List<ErlangTryExpressionsClause> bodies = tryExpr.getTryExpressionsClauseList();
      return !bodies.isEmpty() && PsiTreeUtil.isAncestor(bodies.getFirst(), bindingExpr, false)
             && ContainerUtil.exists(tryExpr.getCrClauseList(), c -> PsiTreeUtil.isAncestor(c, origin, false));
    }
    return false;
  }

  private static boolean isBoundInAllBranches(@NotNull PsiElement clauseOwner, @NotNull String name) {
    if (clauseOwner instanceof ErlangCaseExpression caseExpr) {
      List<ErlangCrClause> clauses = caseExpr.getCrClauseList();
      return !clauses.isEmpty() && ContainerUtil.and(clauses, c -> isBoundInCrClause(c, name));
    }
    if (clauseOwner instanceof ErlangReceiveExpression receiveExpr) {
      List<ErlangCrClause> clauses = receiveExpr.getCrClauseList();
      ErlangAfterClauseBody afterClause = receiveExpr.getAfterClauseBody();
      return (!clauses.isEmpty() || afterClause != null)
             && ContainerUtil.and(clauses, c -> isBoundInCrClause(c, name))
             && (afterClause == null || bindsVariable(afterClause.getClauseBody(), name));
    }
    List<ErlangIfClause> clauses = ((ErlangIfExpression) clauseOwner).getIfClauseList();
    return !clauses.isEmpty() && ContainerUtil.and(clauses, c -> bindsVariable(c.getClauseBody(), name));
  }

  private static boolean isBoundInCrClause(@NotNull ErlangCrClause clause, @NotNull String name) {
    return bindsVariableInPattern(clause.getArgumentDefinition(), name) || bindsVariable(clause.getClauseBody(), name);
  }

  private static boolean bindsVariableInPattern(@Nullable PsiElement pattern, @NotNull String name) {
    if (pattern == null) return false;
    Deque<PsiElement> stack = new ArrayDeque<>();
    stack.push(pattern);
    while (!stack.isEmpty()) {
      ProgressManager.checkCanceled();
      PsiElement el = stack.pop();
      if (el instanceof ErlangQVar) {
        if (name.equals(el.getText()) && !isBinaryWidthExpression(el) && !inMapPatternKey(el)) return true;
        continue;
      }
      for (PsiElement child = el.getFirstChild(); child != null; child = child.getNextSibling()) {
        if (child instanceof ErlangCompositeElement) stack.push(child);
      }
    }
    return false;
  }

  private static boolean bindsVariable(@Nullable PsiElement root, @NotNull String name) {
    if (root == null) return false;
    Deque<PsiElement> stack = new ArrayDeque<>();
    stack.push(root);
    while (!stack.isEmpty()) {
      ProgressManager.checkCanceled();
      PsiElement el = stack.pop();
      if (el instanceof ErlangFunExpression || el instanceof ErlangListComprehension
          || el instanceof ErlangTryExpression || el instanceof ErlangMaybeExpression
          || el instanceof ErlangCatchExpression) {
        continue;
      }
      if (el instanceof ErlangCaseExpression caseExpr) {
        if (caseExpr.getExpression() != null) stack.push(caseExpr.getExpression());
        if (isBoundInAllBranches(caseExpr, name)) return true;
        continue;
      }
      if (el instanceof ErlangReceiveExpression receiveExpr) {
        ErlangAfterClauseBody afterClause = receiveExpr.getAfterClauseBody();
        if (afterClause != null && afterClause.getExpression() != null) stack.push(afterClause.getExpression());
        if (isBoundInAllBranches(receiveExpr, name)) return true;
        continue;
      }
      if (el instanceof ErlangIfExpression ifExpr) {
        if (isBoundInAllBranches(ifExpr, name)) return true;
        continue;
      }
      if (el instanceof ErlangAndalsoExpression || el instanceof ErlangOrelseExpression) {
        ErlangExpression left = ((ErlangFakeBinaryExpression) el).getLeft();
        if (left != null) stack.push(left);
        continue;
      }
      if (el instanceof ErlangFakeBinaryExpression match && isEvaluatedMatch(match)) {
        if (bindsVariableInPattern(match.getLeft(), name)) return true;
        if (match.getRight() != null) stack.push(match.getRight());
        continue;
      }
      for (PsiElement child = el.getFirstChild(); child != null; child = child.getNextSibling()) {
        if (child instanceof ErlangCompositeElement) stack.push(child);
      }
    }
    return false;
  }

  // a qualifier of a comprehension sees neither the pattern of its own generator nor the later qualifiers
  private boolean boundInOwnOrLaterQualifier(PsiElement psiElement) {
    for (ErlangLcExpression qualifier = PsiTreeUtil.getParentOfType(myOrigin, ErlangLcExpression.class);
         qualifier != null;
         qualifier = PsiTreeUtil.getParentOfType(qualifier, ErlangLcExpression.class)) {
      ErlangArgumentDefinition pattern = qualifier.getArgumentDefinition();
      if (pattern != null && !PsiTreeUtil.isAncestor(pattern, myOrigin, false) && PsiTreeUtil.isAncestor(pattern, psiElement, false)) return true;
      for (PsiElement next = qualifier.getNextSibling(); next != null; next = next.getNextSibling()) {
        if (next instanceof ErlangLcExpression && PsiTreeUtil.isAncestor(next, psiElement, false)) return true;
      }
    }
    return false;
  }

  // the left side of a match is bound after its right side is evaluated, and a clause body after the head and the guard of its clause
  private boolean boundAfterOrigin(PsiElement psiElement) {
    for (PsiElement parent = psiElement.getParent(); parent != null && !(parent instanceof PsiFile); parent = parent.getParent()) {
      if (parent instanceof ErlangFakeBinaryExpression match && isEvaluatedMatch(match)) {
        if (PsiTreeUtil.isAncestor(match.getLeft(), psiElement, false) && PsiTreeUtil.isAncestor(match.getRight(), myOrigin, false)) return true;
      }
      else if (parent instanceof ErlangClauseBody body) {
        if (!PsiTreeUtil.isAncestor(body, myOrigin, false) && PsiTreeUtil.isAncestor(body.getParent(), myOrigin, false)) return true;
      }
    }
    return false;
  }

  private boolean inRightSideOfOriginMatch(PsiElement psiElement) {
    for (PsiElement parent = psiElement.getParent(); parent != null && !(parent instanceof PsiFile); parent = parent.getParent()) {
      if (parent instanceof ErlangFakeBinaryExpression match && isEvaluatedMatch(match)
          && PsiTreeUtil.isAncestor(match.getRight(), psiElement, false) && PsiTreeUtil.isAncestor(match.getLeft(), myOrigin, false)) return true;
    }
    return false;
  }

  // a match whose right side is evaluated before its left side is bound; in a pattern, like the head of a clause or the left side
  // of a match, `=` is an alias and both of its sides are bound together
  static boolean isEvaluatedMatch(@NotNull ErlangFakeBinaryExpression match) {
    return (match instanceof ErlangAssignmentExpression || match instanceof ErlangMaybeMatchExpression)
           && PsiTreeUtil.getParentOfType(match, ErlangArgumentDefinition.class, true, ErlangClauseBody.class) == null
           && !inLeftPartOfAssignment(match);
  }

  // a variable bound in the pattern of a generator is a new one, which shadows any variable of the same name outside the pattern;
  // a map key of the pattern is a use of a variable bound before the pattern, never a binding
  private boolean outsideOwnGeneratorPattern(PsiElement psiElement) {
    ErlangArgumentDefinition pattern = PsiTreeUtil.getParentOfType(myOrigin, ErlangArgumentDefinition.class);
    if (pattern == null || !(pattern.getParent() instanceof ErlangLcExpression)) return false;
    if (isBinaryWidthExpression(myOrigin) || inMapPatternKey(myOrigin)) return false;
    return !PsiTreeUtil.isAncestor(pattern, psiElement, false);
  }

  private boolean inDifferentCrClauses(PsiElement psiElement) {
    ErlangCrClause crClause = PsiTreeUtil.getParentOfType(psiElement, ErlangCrClause.class);
    ErlangCrClause crClauseOrigin = PsiTreeUtil.getParentOfType(myOrigin, ErlangCrClause.class);

    if (crClause == null || crClauseOrigin == null) return false;
    if (crClause.getParent() != crClauseOrigin.getParent()) return false;

    ErlangCaseExpression caseExpression = PsiTreeUtil.getParentOfType(psiElement, ErlangCaseExpression.class);
    ErlangCaseExpression caseExpressionOrigin = PsiTreeUtil.getParentOfType(myOrigin, ErlangCaseExpression.class);

    if (caseExpressionOrigin != null && caseExpression == caseExpressionOrigin && crClause != crClauseOrigin) return true;
    return false;
  }

  @NotNull
  public List<ErlangQVar> getAllResults() {
    return myVarList;
  }
}
