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

package org.intellij.erlang.documentation;

import com.intellij.openapi.util.text.StringUtil;
import com.intellij.psi.PsiComment;
import com.intellij.psi.PsiElement;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.util.ObjectUtils;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.ErlangParserDefinition;
import org.intellij.erlang.psi.ErlangAtomAttribute;
import org.intellij.erlang.psi.ErlangAttribute;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.ErlangSpecification;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.List;
import java.util.Set;

final class ErlangFunctionDocProvider implements ElementDocProvider {
  private static final Set<String> FUNCTION_ANNOTATIONS = Set.of("doc", "compile", "dialyzer");

  @NotNull
  private final ErlangFunction myErlangFunction;

  public ErlangFunctionDocProvider(@NotNull ErlangFunction erlangFunction) {
    myErlangFunction = erlangFunction;
  }

  @Nullable
  @Override
  public List<String> getExternalDocUrls() {
    return null;
  }

  @NotNull
  @Override
  public String getDocText() {
    ErlangFunction prevFunction = PsiTreeUtil.getPrevSiblingOfType(myErlangFunction, ErlangFunction.class);
    ErlangSpecification spec = findOwnSpecification(myErlangFunction);
    PsiElement prev = PsiTreeUtil.skipWhitespacesBackward(myErlangFunction);
    while (prev instanceof PsiComment && !ErlangDocUtil.startsLine(prev) ||
           prev instanceof ErlangAttribute attribute && isFunctionAnnotation(attribute)) {
      prev = PsiTreeUtil.skipWhitespacesBackward(prev);
    }
    PsiComment comment = ObjectUtils.tryCast(prev, PsiComment.class);

    String commentText = "";
    if (spec != null) {
      commentText += StringUtil.escapeXmlEntities(spec.getText()).replaceFirst("spec", "<b>Specification:</b><br/>") + "<br/><br/>";
    }
    if (comment != null && comment.getTokenType() == ErlangParserDefinition.ERL_FUNCTION_DOC_COMMENT &&
        ErlangPsiImplUtil.notFromPreviousFunction(comment, prevFunction)) {
      commentText += "<b>Comment:</b><br/>" + ErlangDocUtil.getCommentText(
        ErlangDocUtil.collectPrevComments(comment), "%%", ErlangDocUtil.EDOC_FUNCTION_TAGS);
    }
    return ErlangDocUtil.wrapInPreTag(commentText);
  }

  @Nullable
  private static ErlangSpecification findOwnSpecification(@NotNull ErlangFunction function) {
    ErlangFile file = ObjectUtils.tryCast(function.getContainingFile(), ErlangFile.class);
    if (file == null) return null;
    List<ErlangFunction> others = ContainerUtil.filter(file.getFunctions(), f -> f != function &&
      f.getArity() == function.getArity() && f.getName().equals(function.getName()));
    if (others.isEmpty()) return function.findSpecification();
    int offset = function.getTextOffset();
    ErlangSpecification after = null;
    ErlangSpecification separatedAfter = null;
    for (ErlangSpecification spec : file.getSpecifications()) {
      if (!ErlangPsiImplUtil.isSpecificationOf(spec, function)) continue;
      int specOffset = spec.getTextOffset();
      int from = Math.min(specOffset, offset);
      int to = Math.max(specOffset, offset);
      boolean separated = ContainerUtil.exists(others, f -> f.getTextOffset() > from && f.getTextOffset() < to);
      if (specOffset < offset) {
        if (!separated) return spec;
      }
      else if (!separated) {
        if (after == null) after = spec;
      }
      else if (separatedAfter == null) separatedAfter = spec;
    }
    return after != null ? after : separatedAfter;
  }

  private static boolean isFunctionAnnotation(@NotNull ErlangAttribute attribute) {
    if (attribute.getSpecification() != null) return true;
    ErlangAtomAttribute atomAttribute = attribute.getAtomAttribute();
    return atomAttribute != null && FUNCTION_ANNOTATIONS.contains(atomAttribute.getName());
  }
}
