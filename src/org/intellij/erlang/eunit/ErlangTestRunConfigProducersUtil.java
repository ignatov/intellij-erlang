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

package org.intellij.erlang.eunit;

import com.intellij.execution.actions.ConfigurationContext;
import com.intellij.openapi.module.Module;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.roots.ModuleRootManager;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.openapi.vfs.VfsUtilCore;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.rebar.settings.RebarSettings;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.Collection;

public class ErlangTestRunConfigProducersUtil {
  private static final String REBAR_CONFIG = "rebar.config";

  private ErlangTestRunConfigProducersUtil() {
  }

  public static boolean shouldProduceEunitTestRunConfiguration(@NotNull ConfigurationContext context, @Nullable PsiElement psiElement) {
    return findRebarConfigDirectory(context, psiElement) == null;
  }

  @Nullable
  public static VirtualFile findRebarConfigDirectory(@NotNull ConfigurationContext context, @Nullable PsiElement psiElement) {
    Project project = context.getProject();
    Module module = context.getModule();
    if (project == null || module == null) return null;
    if (StringUtil.isEmpty(RebarSettings.getInstance(project).getRebarPath())) return null;

    Collection<ErlangFile> suites = ErlangUnitTestElementUtil.findFileTestElements(project, context.getDataContext());
    if (!suites.isEmpty()) {
      VirtualFile commonDir = null;
      for (ErlangFile suite : suites) {
        VirtualFile rebarDir = findRebarConfigDirectory(module, suite.getVirtualFile());
        if (rebarDir == null) return null;
        if (commonDir == null) {
          commonDir = rebarDir;
        }
        else if (!commonDir.equals(rebarDir)) {
          return null;
        }
      }
      return commonDir;
    }

    PsiFile containingFile = psiElement != null ? psiElement.getContainingFile() : null;
    return containingFile != null ? findRebarConfigDirectory(module, containingFile.getVirtualFile()) : null;
  }

  @Nullable
  private static VirtualFile findRebarConfigDirectory(@NotNull Module module, @Nullable VirtualFile file) {
    if (file == null) return null;
    VirtualFile contentRoot = findContentRoot(module, file);
    if (contentRoot == null) return null;

    // Prefer the outermost rebar.config within the content root so umbrella projects run from their root.
    VirtualFile rebarDir = null;
    VirtualFile dir = file.isDirectory() ? file : file.getParent();
    while (dir != null) {
      VirtualFile config = dir.findChild(REBAR_CONFIG);
      if (config != null && !config.isDirectory()) {
        rebarDir = dir;
      }
      if (dir.equals(contentRoot)) break;
      dir = dir.getParent();
    }
    return rebarDir;
  }

  @Nullable
  private static VirtualFile findContentRoot(@NotNull Module module, @NotNull VirtualFile file) {
    VirtualFile best = null;
    for (VirtualFile root : ModuleRootManager.getInstance(module).getContentRoots()) {
      if (VfsUtilCore.isAncestor(root, file, false)) {
        if (best == null || VfsUtilCore.isAncestor(best, root, true)) {
          best = root;
        }
      }
    }
    return best;
  }
}
