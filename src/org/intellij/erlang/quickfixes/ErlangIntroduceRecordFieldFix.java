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

package org.intellij.erlang.quickfixes;

import com.intellij.codeInsight.intention.FileModifier.SafeFieldForPreview;
import com.intellij.codeInsight.intention.preview.IntentionPreviewInfo;
import com.intellij.codeInspection.ProblemDescriptor;
import com.intellij.openapi.project.Project;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiReference;
import com.intellij.psi.SmartPointerManager;
import com.intellij.psi.SmartPsiElementPointer;
import com.intellij.psi.impl.source.PostprocessReformattingAspect;
import com.intellij.psi.util.PsiTreeUtil;
import org.intellij.erlang.psi.ErlangRecordDefinition;
import org.intellij.erlang.psi.ErlangRecordExpression;
import org.intellij.erlang.psi.ErlangTypedExpr;
import org.intellij.erlang.psi.ErlangTypedRecordFields;
import org.intellij.erlang.psi.impl.ErlangElementFactory;
import org.intellij.erlang.statistics.ErlangUsageCounters;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.List;

public class ErlangIntroduceRecordFieldFix extends ErlangQuickFixBase {
  @SafeFieldForPreview
  @Nullable
  private final SmartPsiElementPointer<ErlangRecordDefinition> myDefinition;

  public ErlangIntroduceRecordFieldFix(@Nullable ErlangRecordDefinition definition) {
    myDefinition = definition != null ? SmartPointerManager.createPointer(definition) : null;
  }

  @NotNull
  @Override
  public String getFamilyName() {
    return "Introduce record field";
  }

  @Override
  public @NotNull PsiElement getElementToMakeWritable(@NotNull PsiFile currentFile) {
    ErlangRecordDefinition definition = myDefinition != null ? myDefinition.getElement() : null;
    PsiFile file = definition != null ? definition.getContainingFile() : null;
    return file != null ? file : currentFile;
  }

  @Override
  public void applyFix(@NotNull Project project, @NotNull ProblemDescriptor descriptor) {
    ErlangUsageCounters.countQuickFix(project, getClass());
    PsiElement element = descriptor.getPsiElement();
    ErlangTypedRecordFields fields = getRecordFields(element);
    if (fields == null || !fields.getContainingFile().isWritable()) return;
    addField(project, fields, element);
  }

  @Override
  public @NotNull IntentionPreviewInfo generatePreview(@NotNull Project project,
                                                       @NotNull ProblemDescriptor previewDescriptor) {
    PsiElement element = previewDescriptor.getPsiElement();
    ErlangTypedRecordFields fields = getRecordFields(element);
    if (fields == null) return IntentionPreviewInfo.EMPTY;
    PsiFile file = fields.getContainingFile();
    if (file == element.getContainingFile()) {
      addField(project, fields, element);
      return IntentionPreviewInfo.DIFF;
    }
    PsiFile fileCopy = (PsiFile) file.copy();
    ErlangTypedRecordFields fieldsCopy = PsiTreeUtil.findSameElementInCopy(fields, fileCopy);
    addField(project, fieldsCopy, element);
    return new IntentionPreviewInfo.CustomDiff(file.getFileType(), file.getName(), fields.getParent().getText(),
                                               fieldsCopy.getParent().getText());
  }

  @Nullable
  private static ErlangTypedRecordFields getRecordFields(@NotNull PsiElement element) {
    ErlangRecordExpression recordExpression = PsiTreeUtil.getParentOfType(element, ErlangRecordExpression.class);
    PsiReference reference = recordExpression != null ? recordExpression.getReferenceInternal() : null;
    PsiElement resolve = reference != null ? reference.resolve() : null;
    return resolve instanceof ErlangRecordDefinition definition ? definition.getTypedRecordFields() : null;
  }

  private static void addField(@NotNull Project project, @NotNull ErlangTypedRecordFields fields, @NotNull PsiElement element) {
    PsiElement rightBrace = fields.getCurlyRight();
    if (rightBrace != null) {
      PsiElement lastField = PsiTreeUtil.skipWhitespacesAndCommentsBackward(rightBrace);
      List<ErlangTypedExpr> fieldsFromText = ((ErlangTypedRecordFields) ErlangElementFactory
        .createRecordFieldsFromText(project, "x, " + element.getText())).getTypedExprList();
      if (lastField == null || fieldsFromText.size() != 2) return;
      PsiElement comma = fieldsFromText.get(0).getNextSibling();
      PsiElement newField = fieldsFromText.get(1);
      if (lastField == fields.getCurlyLeft()) {
        fields.addBefore(newField, rightBrace);
      }
      else {
        PsiElement lastComment = PsiTreeUtil.skipWhitespacesBackward(rightBrace);
        if (lastComment == lastField) {
          fields.addRangeAfter(comma, newField, lastField);
        }
        else {
          String indent = getLineIndent(lastField);
          Runnable insert = () -> {
            fields.addAfter(comma, lastField);
            PsiElement addedField = fields.addAfter(newField, lastComment);
            fields.addBefore(ErlangElementFactory.createWhitespaceFromText(project, "\n" + (indent != null ? indent : "")), addedField);
          };
          if (indent != null) {
            PostprocessReformattingAspect.getInstance(project).disablePostprocessFormattingInside(insert);
          }
          else {
            insert.run();
          }
        }
      }
    }
  }

  @Nullable
  private static String getLineIndent(@NotNull PsiElement element) {
    String text = element.getContainingFile().getText();
    int offset = element.getTextRange().getStartOffset();
    String indent = text.substring(text.lastIndexOf('\n', offset - 1) + 1, offset);
    return indent.isBlank() ? indent : null;
  }
}
