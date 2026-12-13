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

import com.intellij.codeInspection.LocalQuickFix;
import com.intellij.lang.ASTNode;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.psi.PsiComment;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiWhiteSpace;
import org.intellij.erlang.ErlangTypes;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.psi.impl.ErlangElementFactory;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

public abstract class ErlangQuickFixBase implements LocalQuickFix {
  @Nullable
  static ErlangCompositeElement getAnchorElement(@Nullable ErlangFile file) {
    if (file == null) return null;
    for (PsiElement child = file.getFirstChild(); child != null; child = child.getNextSibling()) {
      if (child instanceof ErlangRecordDefinition || child instanceof ErlangFunction ||
          child instanceof ErlangTypeDefinition || child instanceof ErlangMacrosDefinition ||
          isSpecOrCallback(file, child)) {
        return (ErlangCompositeElement) child;
      }
    }
    return null;
  }

  /**
   * Adds the form and the new lines after it above the anchor, and above the comments that stand directly above the
   * anchor on lines of their own, so that those comments stay with the anchor.
   */
  static void addFormBefore(@NotNull PsiFile file, @NotNull PsiElement form, @NotNull String newLines,
                            @NotNull PsiElement anchor) {
    Project project = file.getProject();
    PsiElement first = withCommentsAbove(anchor);
    PsiElement space = first.getPrevSibling();
    if (first == anchor || !(space instanceof PsiWhiteSpace)) {
      file.addBefore(form, first);
      file.addBefore(ErlangElementFactory.createLeafFromText(project, newLines), first);
      return;
    }
    // an element added before a comment goes above the white space before the comment (CodeEditUtil.addChildren),
    // so add the form above that white space, then put the white space above the form and the new lines below it
    String spaceText = space.getText();
    PsiElement added = file.addBefore(form, space);
    // the insertion replaces the white space node, so take the one below the form
    if (added.getNextSibling() instanceof PsiWhiteSpace below) {
      below.replace(ErlangElementFactory.createLeafFromText(project, newLines));
    }
    file.addBefore(ErlangElementFactory.createLeafFromText(project, spaceText), added);
  }

  @NotNull
  private static PsiElement withCommentsAbove(@NotNull PsiElement anchor) {
    PsiElement result = anchor;
    PsiElement prev = result.getPrevSibling();
    while (prev instanceof PsiWhiteSpace && StringUtil.countNewLines(prev.getText()) == 1 &&
           prev.getPrevSibling() instanceof PsiComment comment && startsLine(comment)) {
      result = comment;
      prev = comment.getPrevSibling();
    }
    return result;
  }

  private static boolean startsLine(@NotNull PsiComment comment) {
    PsiElement prev = comment.getPrevSibling();
    return prev == null || prev instanceof PsiWhiteSpace && prev.getText().contains("\n");
  }

  // a -spec or a -callback is nested in an attribute, which is the child of the file
  private static boolean isSpecOrCallback(@NotNull ErlangFile file, @NotNull PsiElement element) {
    return element instanceof ErlangAttribute attribute &&
           (attribute.getSpecification() != null || attribute.getCallbackSpec() != null) &&
           !ErlangExportFunctionFix.isInConditionalBlock(file, attribute.getTextRange().getStartOffset());
  }

  @NotNull
  @Override
  public String getName() {
    return getFamilyName();
  }

  @NotNull
  static String getListEntriesText(@NotNull PsiElement list) {
    ASTNode node = list.getNode();
    String text = node.getText();
    ASTNode first = node.getFirstChildNode();
    ASTNode last = node.getLastChildNode();
    int start = first != null && first.getElementType() == ErlangTypes.ERL_BRACKET_LEFT ? first.getTextLength() : 0;
    int end = last != null && last != first && last.getElementType() == ErlangTypes.ERL_BRACKET_RIGHT ? text.length() - last.getTextLength() : text.length();
    return text.substring(start, end);
  }
}
