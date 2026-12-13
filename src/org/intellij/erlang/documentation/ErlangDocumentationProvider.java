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

import com.intellij.lang.documentation.AbstractDocumentationProvider;
import com.intellij.lang.documentation.ExternalDocumentationProvider;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.util.Computable;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiManager;
import com.intellij.psi.search.FilenameIndex;
import com.intellij.psi.search.GlobalSearchScope;
import com.intellij.util.ObjectUtils;
import org.intellij.erlang.psi.ErlangAttribute;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.ErlangModule;
import org.intellij.erlang.psi.ErlangSpecification;
import org.intellij.erlang.psi.ErlangTypeDefinition;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.Collection;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

public class ErlangDocumentationProvider extends AbstractDocumentationProvider implements ExternalDocumentationProvider {
  private static final Pattern PATTERN_PSI_LINK = Pattern.compile("([^#]+)(?:#(.*))?");
  // Legacy OTP documentation anchors: "type-Name" and "Name-Arity"
  private static final Pattern PATTERN_LEGACY_ANCHOR = Pattern.compile("(.*?)-(.*)");
  // Modern (OTP 27+) documentation anchors: "t:Name/Arity" (type), "c:Name/Arity" (callback) and "Name/Arity"
  private static final Pattern PATTERN_MODERN_ANCHOR = Pattern.compile("(?:([tc]):)?(.+)/(\\d+)");

  @Nullable
  @Override
  public List<String> getUrlFor(@NotNull PsiElement element, @Nullable PsiElement originalElement) {
    ElementDocProvider elementDocProvider = ElementDocProviderFactory.create(element);
    if (elementDocProvider != null) {
      return elementDocProvider.getExternalDocUrls();
    }
    return null;
  }

  @Nullable
  @Override
  public String generateDoc(@NotNull PsiElement element, @Nullable PsiElement originalElement) {
    ElementDocProvider elementDocProvider = ElementDocProviderFactory.create(element, originalElement);
    if (elementDocProvider instanceof ErlangSdkDocProviderBase) {
      // the platform shows it when the OTP documentation cannot be fetched
      if (element instanceof ErlangFunction function) {
        String docText = new ErlangFunctionDocProvider(function).getDocText();
        return docText.equals(ErlangDocUtil.wrapInPreTag("")) ? null : docText;
      }
      if (element instanceof ErlangModule module) return new ErlangModuleDocProvider(module).getDocText();
      return null;
    }
    return elementDocProvider != null ? elementDocProvider.getDocText() : null;
  }

  @Nullable
  @Override
  public String getQuickNavigateInfo(PsiElement element, PsiElement originalElement) {
    if (!(element instanceof ErlangFunction function)) return null;
    String info = ErlangPsiImplUtil.createFunctionPresentation(function);
    ErlangModule module = function.getContainingFile() instanceof ErlangFile file ? file.getModule() : null;
    if (module != null) {
      info = ErlangPsiImplUtil.toAtomName(module.getName()) + ":" + info;
    }
    ErlangSpecification spec = function.findSpecification();
    if (spec != null) {
      PsiElement specAttribute = spec.getParent() instanceof ErlangAttribute attribute ? attribute : spec;
      info += "\n" + specAttribute.getText();
    }
    return StringUtil.escapeXmlEntities(info).replace("\n", "<br/>");
  }

  @Nullable
  @Override
  public PsiElement getDocumentationElementForLink(@NotNull PsiManager psiManager,
                                                   @NotNull String link,
                                                   @Nullable PsiElement context) {
    Project project = psiManager.getProject();
    Matcher linkMatcher = PATTERN_PSI_LINK.matcher(link);
    if (linkMatcher.matches()) {
      String moduleName = linkMatcher.group(1);
      @NotNull Collection<VirtualFile> vFiles = FilenameIndex.getVirtualFilesByName(moduleName + ".erl", GlobalSearchScope.allScope(project));
      for (VirtualFile vFile : vFiles) {
        PsiFile psiFile = psiManager.findFile(vFile);
        if (psiFile instanceof ErlangFile erlFile) {
          String anchor = linkMatcher.group(2);
          if (anchor == null) {
            return erlFile.getModule();
          }
          Matcher modernMatcher = PATTERN_MODERN_ANCHOR.matcher(anchor);
          if (modernMatcher.matches()) {
            String kind = modernMatcher.group(1);
            int arity = StringUtil.parseInt(modernMatcher.group(3), -1);
            if (kind == null && arity >= 0) {
              return erlFile.getFunction(modernMatcher.group(2), arity);
            }
            if ("t".equals(kind)) {
              ErlangTypeDefinition type = arity >= 0 ? erlFile.getType(modernMatcher.group(2), arity) : null;
              return type != null ? type : erlFile.getType(modernMatcher.group(2));
            }
            return erlFile.getModule();
          }
          Matcher legacyMatcher = PATTERN_LEGACY_ANCHOR.matcher(anchor);
          if (legacyMatcher.matches()) {
            String functionName = legacyMatcher.group(1);
            if (functionName.equals("type")) {
              return erlFile.getType(legacyMatcher.group(2));
            }
            int arity = StringUtil.isNotNegativeNumber(legacyMatcher.group(2)) ? StringUtil.parseInt(legacyMatcher.group(2), -1) : -1;
            if (arity >= 0) {
              return erlFile.getFunction(functionName, arity);
            }
          }
          return erlFile.getModule();
        }
      }
    }
    return super.getDocumentationElementForLink(psiManager, link, context);
  }

  @Nullable
  @Override
  public String fetchExternalDocumentation(Project project, final PsiElement element, List<String> docUrls, boolean onHover) {
    ErlangSdkDocProviderBase externalDocProvider = ApplicationManager.getApplication().runReadAction((Computable<ErlangSdkDocProviderBase>) () -> ObjectUtils.tryCast(ElementDocProviderFactory.create(element), ErlangSdkDocProviderBase.class));
    return externalDocProvider != null ? externalDocProvider.getDocText() : null;
  }

  @Override
  public boolean hasDocumentationFor(PsiElement element, PsiElement originalElement) {
    return ElementDocProviderFactory.create(element) instanceof ErlangSdkDocProviderBase;
  }

  @Override
  public boolean canPromptToConfigureDocumentation(PsiElement element) {
    return false;
  }

  @Override
  public void promptToConfigureDocumentation(PsiElement element) {
  }
}
