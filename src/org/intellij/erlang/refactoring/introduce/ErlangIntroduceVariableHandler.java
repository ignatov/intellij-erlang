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

package org.intellij.erlang.refactoring.introduce;

import com.intellij.codeInsight.CodeInsightUtilCore;
import com.intellij.openapi.actionSystem.DataContext;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.diagnostic.Logger;
import com.intellij.openapi.editor.Editor;
import com.intellij.openapi.editor.SelectionModel;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.util.Pair;
import com.intellij.openapi.util.Pass;
import com.intellij.openapi.util.TextRange;
import com.intellij.psi.PsiDocumentManager;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiParserFacade;
import com.intellij.psi.PsiPolyVariantReference;
import com.intellij.psi.PsiReference;
import com.intellij.psi.ResolveResult;
import com.intellij.psi.codeStyle.CodeStyleManager;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.refactoring.RefactoringActionHandler;
import com.intellij.refactoring.introduce.inplace.InplaceVariableIntroducer;
import com.intellij.refactoring.introduce.inplace.OccurrencesChooser;
import com.intellij.refactoring.util.CommonRefactoringUtil;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.psi.impl.ErlangElementFactory;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.intellij.erlang.refactoring.ErlangRefactoringUtil;
import org.intellij.erlang.refactoring.VariableTextBuilder;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;

public class ErlangIntroduceVariableHandler implements RefactoringActionHandler {
  private final static Logger LOG = Logger.getInstance(ErlangIntroduceVariableHandler.class);

  public enum ReplaceStrategy {
    ALL, SINGLE, ASK
  }

  private final ReplaceStrategy myReplaceStrategy;

  public ErlangIntroduceVariableHandler(ReplaceStrategy replaceStrategy) {
    myReplaceStrategy = replaceStrategy;
  }

  public ErlangIntroduceVariableHandler() {
    this(ReplaceStrategy.ASK);
  }

  @Override
  public void invoke(@NotNull Project project,
                     @NotNull Editor editor,
                     @NotNull PsiFile file,
                     @Nullable DataContext dataContext) {
    if (!CommonRefactoringUtil.checkReadOnlyStatus(file)) {
      return;
    }

    SelectionModel selectionModel = editor.getSelectionModel();
    if (selectionModel.hasSelection()) {
      Pair<PsiElement, PsiElement> pair = ErlangRefactoringUtil.selectionToElements(file, selectionModel);

      if (pair.first == null || pair.second == null) {
        showCannotPerformError(project, editor);
        return;
      }

      ErlangExpression selectedExpression = getSelectedExpression(pair.first, pair.second);

      if (selectedExpression == null) {
        showCannotPerformError(project, editor);
      }
      else {
        List<PsiElement> occurrences = myReplaceStrategy == ReplaceStrategy.SINGLE
                                       ? List.of(selectedExpression)
                                       : getOccurrences(selectedExpression);
        if (canIntroduce(selectedExpression, occurrences)) {
          performOnElement(editor, selectedExpression);
        }
        else {
          showCannotPerformError(project, editor);
        }
      }
      return;
    }

    smartIntroduce(editor, file);
  }

  @Nullable
  private static ErlangExpression getSelectedExpression(@NotNull PsiElement element1, @NotNull PsiElement element2) {
    PsiElement parent = PsiTreeUtil.findCommonParent(element1, element2);
    if (parent == null) {
      return null;
    }
    if (parent instanceof ErlangExpression) {
      return (ErlangExpression) parent;
    }
    return PsiTreeUtil.getParentOfType(parent, ErlangExpression.class);
  }

  private void smartIntroduce(@NotNull Editor editor, @NotNull PsiFile file) {
    ErlangRefactoringUtil.smartIntroduce(editor, file,
                                         new ErlangRefactoringUtil.Extractor() {
                                           @Override
                                           public boolean checkContext(@NotNull PsiFile file,
                                                                       @NotNull Editor editor,
                                                                       @Nullable PsiElement element) {
                                             return checkIntroduceContext(file, editor, element);
                                           }

                                           @Override
                                           public void process(@NotNull Editor editor,
                                                               @NotNull ErlangExpression expression) {
                                             performOnElement(editor, expression);
                                           }
                                         }
    );
  }

  private void performActionOnElementOccurrences(@NotNull final Editor editor,
                                                 @NotNull final ErlangExpression expression) {
    switch (myReplaceStrategy) {
      case ASK -> {
        List<PsiElement> occurrences = getOccurrences(expression);
        if (!canIntroduce(expression, occurrences)) {
          showCannotPerformError(expression.getProject(), editor);
          return;
        }
        OccurrencesChooser.simpleChooser(editor).showChooser(
          expression,
          occurrences,
          new Pass<>() {
            @Override
            public void pass(OccurrencesChooser.ReplaceChoice replaceChoice) {
              performInplaceIntroduce(editor, expression, replaceChoice == OccurrencesChooser.ReplaceChoice.ALL);
            }
          });
      }
      case ALL -> performInplaceIntroduce(editor, expression, true);
      case SINGLE -> performInplaceIntroduce(editor, expression, false);
    }
  }

  private void performOnElement(@NotNull Editor editor, @NotNull ErlangExpression expression) {
    performActionOnElementOccurrences(editor, expression);
  }

  private static void performInplaceIntroduce(@NotNull Editor editor,
                                              @NotNull ErlangExpression expression,
                                              boolean replaceAll) {
    List<PsiElement> occurrences = replaceAll ? getOccurrences(expression) : new ArrayList<>(List.of(expression));
    if (!canIntroduce(expression, occurrences) || writesMatchIntoBinarySegment(expression, occurrences)) {
      showCannotPerformError(expression.getProject(), editor);
      return;
    }
    PsiElement declaration = performElement(editor, expression, occurrences);

    ErlangQVar target = PsiTreeUtil.findChildOfType(declaration, ErlangQVar.class);
    if (target == null) {
      return;
    }

    editor.getCaretModel().moveToOffset(target.getTextRange().getStartOffset());
    if (!editor.getSettings().isVariableInplaceRenameEnabled()) {
      editor.getSelectionModel().removeSelection();
      return;
    }
    InplaceVariableIntroducer<PsiElement> introducer = new ErlangInplaceVariableIntroducer(target, editor, expression.getProject(), occurrences);
    introducer.performInplaceRefactoring(new LinkedHashSet<>());
  }

  @Nullable
  private static PsiElement performElement(Editor editor,
                                           @NotNull ErlangExpression expression,
                                           @NotNull List<PsiElement> occurrences) {
    VariableTextBuilder builder = new VariableTextBuilder();
    expression.accept(builder);
    String newName = builder.result();
    ErlangExpression initializer = ErlangPsiImplUtil.getNotParenthesizedExpression(expression);
    String newText = initializer != null ? newName + " = " + initializer.getText() : null;
    Project project = expression.getProject();
    if (PsiTreeUtil.hasErrorElements(expression)) {
      showCannotPerformError(project, editor, "Selected expression contains errors");
      return null;
    }
    PsiElement declaration = null;
    try {
      declaration = newText != null ? ErlangElementFactory.createExpressionFromText(project, newText) : null;
    }
    catch (Exception e) {
      LOG.error("Can't create a new expression:\n" + newText + "\n", e);
    }
    if (declaration == null) {
      showCannotPerformError(project, editor);
      return null;
    }
    if (usesVariablesUnboundAtAnchor(occurrences)) {
      showCannotPerformError(project, editor, "Selected expression uses variables that are not bound where the new variable would be declared");
      return null;
    }

    declaration = performReplace(newName, declaration, expression, occurrences);
    declaration = CodeInsightUtilCore.forcePsiPostprocessAndRestoreElement(declaration);

    return declaration;
  }

  private static void modifyDeclaration(@NotNull PsiElement declaration) {
    if (PsiTreeUtil.getParentOfType(declaration, ErlangArgumentDefinition.class) != null) return;

    PsiElement comma = ErlangElementFactory.createLeafFromText(declaration.getProject(), ",\n");
    PsiElement newLineNode = PsiParserFacade.getInstance(declaration.getProject()).createWhiteSpaceFromText("\n");
    PsiElement parent = declaration.getParent();
    PsiElement psiElement = parent.addAfter(comma, declaration);
    parent.addAfter(newLineNode, psiElement);
  }

  private static PsiElement performReplace(@NotNull final String newName,
                                           @NotNull final PsiElement declaration,
                                           @NotNull ErlangExpression initializer,
                                           @NotNull final List<PsiElement> occurrences) {
    Project project = declaration.getProject();
    return WriteCommandAction.writeCommandAction(project, initializer.getContainingFile()).withName("Extract Variable").compute(() -> {
      boolean alone = occurrences.size() == 1 && occurrences.getFirst().getParent() instanceof ErlangClauseBody;
      PsiElement createdDeclaration = replaceLeftmostArgumentDefinition(declaration, occurrences);
      if (createdDeclaration == null) {
        createdDeclaration = addDeclaration(declaration, occurrences);
      }
      if (alone) {
        PsiElement firstItem = ContainerUtil.getFirstItem(occurrences);
        if (firstItem != null) firstItem.delete();
      }
      else {
        if (createdDeclaration != null) {
          modifyDeclaration(createdDeclaration);
        }

        PsiElement newExpression = ErlangElementFactory.createQVarFromText(project, newName);
        for (PsiElement occurrence : occurrences) {
          ErlangPsiImplUtil.getOutermostParenthesizedExpression((ErlangExpression) occurrence).replace(newExpression);
        }
      }
      return createdDeclaration;
    });
  }

  private static PsiElement addDeclaration(@NotNull PsiElement declaration, @NotNull List<PsiElement> occurrences) {
    PsiElement anchor = findAnchor(occurrences);
    assert anchor != null;
    PsiElement parent = anchor.getParent();
    return parent.addBefore(declaration, anchor);
  }

  private static boolean usesVariablesUnboundAtAnchor(@NotNull List<PsiElement> occurrences) {
    for (PsiElement occurrence : occurrences) {
      if (PsiTreeUtil.getParentOfType(occurrence, ErlangArgumentDefinition.class) != null) return false;
    }
    PsiElement anchor = findAnchor(occurrences);
    if (anchor == null) return false;
    for (PsiElement occurrence : occurrences) {
      for (ErlangQVar variable : PsiTreeUtil.findChildrenOfType(occurrence, ErlangQVar.class)) {
        PsiReference reference = variable.getReference();
        if (!(reference instanceof PsiPolyVariantReference polyReference)) continue;
        for (ResolveResult result : polyReference.multiResolve(false)) {
          PsiElement binding = result.getElement();
          if (binding != null && PsiTreeUtil.isAncestor(anchor, binding, false) && !PsiTreeUtil.isAncestor(occurrence, binding, false)) {
            return true;
          }
        }
      }
    }
    return false;
  }

  @Nullable
  private static PsiElement replaceLeftmostArgumentDefinition(@NotNull PsiElement declaration,
                                                              @NotNull List<PsiElement> occurrences) {
    PsiElement argDef = extractLeftmostArgumentDefinition(occurrences);
    return argDef == null ? null : argDef.replace(declaration);
  }

  @Nullable
  private static PsiElement extractLeftmostArgumentDefinition(@NotNull List<PsiElement> occurrences) {
    int occurrenceIndex = leftmostArgumentDefinitionIndex(occurrences);
    return occurrenceIndex == -1 ? null : occurrences.remove(occurrenceIndex);
  }

  private static int leftmostArgumentDefinitionIndex(@NotNull List<PsiElement> occurrences) {
    int occurrenceOffset = Integer.MAX_VALUE;
    int occurrenceIndex = -1;
    int currentOccurrenceIndex = 0;

    for (PsiElement occurrence : occurrences) {
      ErlangArgumentDefinition argDef = PsiTreeUtil.getParentOfType(occurrence, ErlangArgumentDefinition.class);

      if (argDef != null) {
        int startOffset = argDef.getTextRange().getStartOffset();

        if (startOffset < occurrenceOffset) {
          occurrenceOffset = startOffset;
          occurrenceIndex = currentOccurrenceIndex;
        }
      }

      currentOccurrenceIndex++;
    }

    return occurrenceIndex;
  }

  private static boolean checkIntroduceContext(@NotNull PsiFile file,
                                               @NotNull Editor editor,
                                               @Nullable PsiElement element) {
    if (!isValidIntroduceContext(element)) {
      showCannotPerformError(file.getProject(), editor);
      return false;
    }
    return true;
  }

  private static void showCannotPerformError(@NotNull Project project, @NotNull Editor editor) {
    showCannotPerformError(project, editor, "Cannot Perform Refactoring");
  }

  private static void showCannotPerformError(@NotNull Project project,
                                             @NotNull Editor editor,
                                             @NotNull String message) {
    CommonRefactoringUtil.showErrorHint(project, editor, message, "Cannot Perform Refactoring", "refactoring.extractVariable");
  }

  private static boolean isValidIntroduceContext(@Nullable PsiElement element) {
    return PsiTreeUtil.getParentOfType(element, ErlangClauseBody.class) != null;
  }

  private static boolean canIntroduce(@NotNull ErlangExpression expression, @NotNull List<PsiElement> occurrences) {
    if (occurrences.isEmpty()) return false;
    return isValidIntroduceContext(expression) || ContainerUtil.exists(occurrences, ErlangIntroduceVariableHandler::isInArgumentDefinition);
  }

  private static boolean isInArgumentDefinition(@NotNull PsiElement element) {
    return PsiTreeUtil.getParentOfType(element, ErlangArgumentDefinition.class) != null;
  }

  @Nullable
  private static PsiElement findAnchor(@NotNull List<PsiElement> occurrences) {
    PsiElement anchor = occurrences.getFirst();
    next:
    do {
      ErlangCompositeElement clause = PsiTreeUtil.getParentOfType(anchor, ErlangClauseBody.class, ErlangTryExpressionsClause.class, ErlangBeginEndBody.class);

      int minOffset = Integer.MAX_VALUE;
      for (PsiElement element : occurrences) {
        minOffset = Math.min(minOffset, element.getTextOffset());
        if (!PsiTreeUtil.isAncestor(clause, element, true)) {
          if (clause == null) return null;
          anchor = clause;
          continue next;
        }
      }

      if (clause == null) {
        return null;
      }

      PsiElement child = null;
      PsiElement[] children = clause.getChildren();
      for (PsiElement aChildren : children) {
        child = aChildren;
        if (child.getTextRange().contains(minOffset)) {
          break;
        }
      }

      return child;
    }
    while (true);
  }

  @NotNull
  private static List<PsiElement> getOccurrences(@NotNull ErlangExpression expression) {
    ErlangArgumentDefinition pattern = getClausePattern(expression);
    if (pattern == null) {
      ErlangFunctionClause function = PsiTreeUtil.getParentOfType(expression, ErlangFunctionClause.class);
      List<PsiElement> occurrences = ErlangRefactoringUtil.getOccurrences(expression, function);
      occurrences.removeIf(o -> getClausePattern(o) != null || o != expression && isInBinarySegmentPattern(o));
      if (ContainerUtil.exists(occurrences, ErlangIntroduceVariableHandler::isInArgumentDefinition)) {
        return occurrences;
      }
      return ContainerUtil.filter(occurrences, ErlangIntroduceVariableHandler::isValidIntroduceContext);
    }
    PsiElement head = pattern.getParent();
    PsiElement scope = head instanceof ErlangArgumentDefinitionList || head instanceof ErlangLcExpression ? head.getParent() : head;
    List<PsiElement> occurrences = ErlangRefactoringUtil.getOccurrences(expression, scope);
    occurrences.removeIf(o -> {
      if (o != expression && isInBinarySegmentPattern(o)) return true;
      ErlangArgumentDefinition otherPattern = getClausePattern(o);
      if (otherPattern != null && otherPattern.getParent() != head) return true;
      return head instanceof ErlangLcExpression && otherPattern == null && isEvaluatedBeforeGenerator(o, (ErlangLcExpression) head);
    });
    return occurrences;
  }

  private static boolean isEvaluatedBeforeGenerator(@NotNull PsiElement element, @NotNull ErlangLcExpression generator) {
    for (PsiElement child : generator.getParent().getChildren()) {
      if (child instanceof ErlangLcExpression && PsiTreeUtil.isAncestor(child, element, false)) {
        return child.getTextRange().getStartOffset() <= generator.getTextRange().getStartOffset();
      }
    }
    return false;
  }

  private static boolean isInBinarySegmentPattern(@NotNull PsiElement element) {
    ErlangBinElement segment = PsiTreeUtil.getParentOfType(element, ErlangBinElement.class, true, ErlangArgumentDefinition.class);
    return segment != null && isInArgumentDefinition(segment);
  }

  private static boolean writesMatchIntoBinarySegment(@NotNull ErlangExpression expression, @NotNull List<PsiElement> occurrences) {
    if (isInBinarySegmentPattern(expression) && !isPlainBinarySegmentValue(expression)) return true;
    int index = leftmostArgumentDefinitionIndex(occurrences);
    return index != -1 && isInBinarySegmentPattern(occurrences.get(index));
  }

  private static boolean isPlainBinarySegmentValue(@NotNull ErlangExpression expression) {
    ErlangExpression value = ErlangPsiImplUtil.getOutermostParenthesizedExpression(expression);
    return value.getParent() instanceof ErlangBinElement segment &&
           segment.getExpressionList().size() == 1 &&
           segment.getOptBitTypeList() == null &&
           segment.getOpMinus() == null && segment.getOpPlus() == null && segment.getBnot() == null && segment.getNot() == null &&
           PsiTreeUtil.findChildOfType(value, ErlangStringLiteral.class, false) == null;
  }

  @Nullable
  private static ErlangArgumentDefinition getClausePattern(@NotNull PsiElement element) {
    ErlangArgumentDefinition argDef = PsiTreeUtil.getParentOfType(element, ErlangArgumentDefinition.class);
    if (argDef == null) return null;
    PsiElement parent = argDef.getParent();
    return parent instanceof ErlangArgumentDefinitionList && parent.getParent() instanceof ErlangFunctionClause ? null : argDef;
  }

  @Override
  public void invoke(@NotNull Project project, @NotNull PsiElement @NotNull [] elements, DataContext dataContext) {
  }

  private static class ErlangInplaceVariableIntroducer extends InplaceVariableIntroducer<PsiElement> {
    private final ErlangQVar myTarget;

    public ErlangInplaceVariableIntroducer(ErlangQVar target,
                                           Editor editor,
                                           Project project,
                                           @NotNull List<PsiElement> occurrences) {
      super(target, editor, project, "Introduce Variable", occurrences.toArray(new PsiElement[0]), null);
      myTarget = target;
    }

    @Override
    protected PsiElement checkLocalScope() {
      return myTarget.getContainingFile();
    }

    @Override
    protected void moveOffsetAfter(boolean success) {
      if (success) {
        reformatDeclaration();
      }
      super.moveOffsetAfter(success);
    }

    private void reformatDeclaration() {
      PsiDocumentManager.getInstance(myProject).commitDocument(myEditor.getDocument());
      ErlangAssignmentExpression declaration = PsiTreeUtil.getParentOfType(getVariable(), ErlangAssignmentExpression.class);
      if (declaration == null) return;
      PsiFile file = declaration.getContainingFile();
      TextRange range = declaration.getTextRange();
      WriteCommandAction.writeCommandAction(myProject, file).withName(getCommandName())
        .run(() -> CodeStyleManager.getInstance(myProject).reformatRange(file, range.getStartOffset(), range.getEndOffset()));
    }
  }
}
