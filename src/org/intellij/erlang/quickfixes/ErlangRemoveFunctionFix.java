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

import com.intellij.codeInspection.ProblemDescriptor;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.psi.PsiComment;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiWhiteSpace;
import com.intellij.psi.util.PsiTreeUtil;
import org.intellij.erlang.ErlangParserDefinition;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.ErlangSpecification;
import org.intellij.erlang.statistics.ErlangUsageCounters;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.ArrayList;
import java.util.List;
import java.util.regex.Pattern;

public class ErlangRemoveFunctionFix extends ErlangQuickFixBase {
  private static final Pattern ENCODING = Pattern.compile("coding\\s*[:=]\\s*[-a-zA-Z0-9_]+");

  @NotNull
  @Override
  public String getFamilyName() {
    return "Remove function";
  }

  @Override
  public void applyFix(@NotNull Project project, @NotNull ProblemDescriptor descriptor) {
    ErlangUsageCounters.countQuickFix(project, getClass());
    ErlangFunction function = PsiTreeUtil.getParentOfType(descriptor.getPsiElement(), ErlangFunction.class);
    if (function != null) {
      ErlangSpecification specification = function.findSpecification();
      PsiElement specAttribute = specification != null ? specification.getParent() : null;
      for (PsiComment comment : commentsAbove(function, specAttribute)) {
        comment.delete();
      }
      if (specAttribute != null) {
        specAttribute.delete();
      }
      function.delete();
    }
  }

  // The comments on their own lines right above the function, or above its -spec, with no empty line in between.
  @NotNull
  private static List<PsiComment> commentsAbove(@NotNull PsiElement function, @Nullable PsiElement specAttribute) {
    List<PsiComment> result = new ArrayList<>();
    PsiElement current = function;
    while (true) {
      PsiElement prev = current.getPrevSibling();
      if (prev instanceof PsiWhiteSpace) {
        if (StringUtil.countNewLines(prev.getText()) > 1) break;
        prev = prev.getPrevSibling();
      }
      if (prev instanceof PsiComment comment && startsLine(comment) && !isFileHeader(comment)) {
        result.add(comment);
      }
      else if (prev == null || prev != specAttribute) {
        break;
      }
      current = prev;
    }
    return result;
  }

  // The #! line of an escript, its second line and its %%! line of emulator arguments,
  // and an encoding comment on line 1 or 2 as epp:read_encoding reads it.
  private static boolean isFileHeader(@NotNull PsiComment comment) {
    if (comment.getTokenType() == ErlangParserDefinition.ERL_SHEBANG) return true;
    PsiElement first = comment.getContainingFile().getFirstChild();
    boolean escript = first instanceof PsiComment firstComment && firstComment.getTokenType() == ErlangParserDefinition.ERL_SHEBANG;
    if (escript && comment.getText().startsWith("%%!") && PsiTreeUtil.skipWhitespacesAndCommentsBackward(comment) == null) {
      return true;
    }
    int line = StringUtil.countNewLines(comment.getContainingFile().getViewProvider().getContents().subSequence(0, comment.getTextOffset()));
    return line == 1 && escript || line <= 1 && ENCODING.matcher(comment.getText()).find();
  }

  private static boolean startsLine(@NotNull PsiComment comment) {
    PsiElement prev = comment.getPrevSibling();
    return prev == null || prev instanceof PsiWhiteSpace && (prev.getText().contains("\n") || prev.getPrevSibling() == null);
  }
}
