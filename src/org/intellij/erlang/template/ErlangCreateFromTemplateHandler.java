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

package org.intellij.erlang.template;

import com.intellij.ide.fileTemplates.DefaultCreateFromTemplateHandler;
import com.intellij.ide.fileTemplates.FileTemplate;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.psi.PsiDirectory;
import com.intellij.psi.PsiElement;
import com.intellij.util.IncorrectOperationException;
import com.intellij.util.ObjectUtils;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.jetbrains.annotations.NotNull;

import java.util.Map;

public class ErlangCreateFromTemplateHandler extends DefaultCreateFromTemplateHandler {
  private static final String NAME_ATOM = FileTemplate.ATTRIBUTE_NAME + "_ATOM";

  @Override
  public boolean handlesTemplate(FileTemplate template) {
    return template.isTemplateOfType(ErlangFileType.MODULE) ||
      template.isTemplateOfType(ErlangFileType.HEADER) ||
      template.isTemplateOfType(ErlangFileType.TERMS) ||
      template.isTemplateOfType(ErlangFileType.APP);
  }

  @Override
  public @NotNull PsiElement createFromTemplate(@NotNull Project project,
                                                @NotNull PsiDirectory directory,
                                                String fileName,
                                                @NotNull FileTemplate template,
                                                @NotNull String templateText,
                                                @NotNull Map<String, Object> props) throws IncorrectOperationException {
    Object nameAtom = props.get(NAME_ATOM);
    if (nameAtom instanceof String) {
      templateText = mergeQuotedAtomSuffixes(templateText, (String) nameAtom);
    }
    return super.createFromTemplate(project, directory, fileName, template, templateText, props);
  }

  @Override
  public void prepareProperties(Map<String, Object> props, String fileName, FileTemplate template, Project project) {
    super.prepareProperties(props, fileName, template, project);
    String name = String.valueOf(props.get(FileTemplate.ATTRIBUTE_NAME));
    String extension = template.getExtension();
    if (!StringUtil.isEmpty(extension)) {
      String suffix = "." + extension;
      if (name.length() > suffix.length() && name.endsWith(suffix)) {
        name = name.substring(0, name.length() - suffix.length());
      }
    }
    props.put(NAME_ATOM, toAtom(name));
  }

  @Override
  public void prepareProperties(Map<String, Object> props) {
    Object nameAtom = props.get(NAME_ATOM);
    if (nameAtom == null || nameAtom.toString().isEmpty()) {
      props.put(NAME_ATOM, toAtom(String.valueOf(props.get(FileTemplate.ATTRIBUTE_NAME))));
    }
  }

  private static String toAtom(String name) {
    return ObjectUtils.notNull(ErlangPsiImplUtil.toAtomName(name), name);
  }

  private static @NotNull String mergeQuotedAtomSuffixes(@NotNull String text, @NotNull String nameAtom) {
    int atomLen = nameAtom.length();
    if (atomLen < 2 || nameAtom.charAt(0) != '\'' || nameAtom.charAt(atomLen - 1) != '\'') {
      return text;
    }
    int pos = 0;
    int idx = text.indexOf(nameAtom, pos);
    if (idx < 0) return text;

    StringBuilder result = null;
    while (idx >= 0) {
      int after = idx + atomLen;
      int suffixEnd = after;
      while (suffixEnd < text.length() && isAtomPart(text.charAt(suffixEnd))) {
        suffixEnd++;
      }
      if (suffixEnd > after) {
        if (result == null) {
          result = new StringBuilder(text.length());
        }
        result.append(text, pos, after - 1);
        result.append(text, after, suffixEnd);
        result.append('\'');
        pos = suffixEnd;
      }
      idx = text.indexOf(nameAtom, suffixEnd);
    }
    if (result == null) return text;
    result.append(text, pos, text.length());
    return result.toString();
  }

  private static boolean isAtomPart(char c) {
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_' || c == '@';
  }
}
