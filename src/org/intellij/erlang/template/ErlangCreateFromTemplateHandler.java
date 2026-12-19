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
import com.intellij.util.ObjectUtils;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;

import java.util.Map;

public class ErlangCreateFromTemplateHandler extends DefaultCreateFromTemplateHandler {
  private static final String NAME_ATOM = FileTemplate.ATTRIBUTE_NAME + "_ATOM";
  private static final String NAME_STATE_ATOM = FileTemplate.ATTRIBUTE_NAME + "_STATE_ATOM";
  private static final String NAME_SUP_ATOM = FileTemplate.ATTRIBUTE_NAME + "_SUP_ATOM";

  @Override
  public boolean handlesTemplate(FileTemplate template) {
    return template.isTemplateOfType(ErlangFileType.MODULE) ||
      template.isTemplateOfType(ErlangFileType.HEADER) ||
      template.isTemplateOfType(ErlangFileType.TERMS) ||
      template.isTemplateOfType(ErlangFileType.APP);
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
    props.put(NAME_STATE_ATOM, toAtom(name + "_state"));
    props.put(NAME_SUP_ATOM, toAtom(name + "_sup"));
  }

  @Override
  public void prepareProperties(Map<String, Object> props) {
    String name = String.valueOf(props.get(FileTemplate.ATTRIBUTE_NAME));
    putAtomIfMissing(props, NAME_ATOM, name);
    putAtomIfMissing(props, NAME_STATE_ATOM, name + "_state");
    putAtomIfMissing(props, NAME_SUP_ATOM, name + "_sup");
  }

  private static void putAtomIfMissing(Map<String, Object> props, String key, String name) {
    Object value = props.get(key);
    if (value == null || value.toString().isEmpty()) {
      props.put(key, toAtom(name));
    }
  }

  private static String toAtom(String name) {
    return ObjectUtils.notNull(ErlangPsiImplUtil.toAtomName(name), name);
  }
}
