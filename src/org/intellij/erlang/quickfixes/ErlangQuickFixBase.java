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
import com.intellij.psi.PsiElement;
import org.intellij.erlang.ErlangTypes;
import org.intellij.erlang.psi.*;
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
