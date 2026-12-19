/*
 * Copyright 2012-2026 Sergey Ignatov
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

package org.intellij.erlang.rename;

import com.intellij.openapi.util.io.FileUtilRt;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiElement;
import com.intellij.refactoring.listeners.RefactoringElementListener;
import com.intellij.refactoring.rename.RenamePsiElementProcessor;
import com.intellij.usageView.UsageInfo;
import com.intellij.util.IncorrectOperationException;
import com.intellij.util.containers.MultiMap;
import org.intellij.erlang.psi.ErlangModule;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

/**
 * A module is renamed together with its file, so a name that another file of the directory already has is refused
 * before the callers are rewritten: the file could not be renamed, and the callers would name the other module.
 */
public class ErlangRenameModuleProcessor extends RenamePsiElementProcessor {
  @Override
  public boolean canProcessElement(@NotNull PsiElement element) {
    return element instanceof ErlangModule;
  }

  @Override
  public void findExistingNameConflicts(@NotNull PsiElement element, @NotNull String newName, @NotNull MultiMap<PsiElement, String> conflicts) {
    String conflict = existingFileConflict(element, newName);
    if (conflict != null) conflicts.putValue(element, conflict);
  }

  @Override
  public void renameElement(@NotNull PsiElement element, @NotNull String newName, UsageInfo[] usages,
                            @Nullable RefactoringElementListener listener) throws IncorrectOperationException {
    String conflict = existingFileConflict(element, newName);
    if (conflict != null) throw new IncorrectOperationException(conflict);
    super.renameElement(element, newName, usages, listener);
  }

  @Nullable
  private static String existingFileConflict(@NotNull PsiElement element, @NotNull String newName) {
    VirtualFile file = element.getContainingFile().getVirtualFile();
    VirtualFile directory = file != null ? file.getParent() : null;
    if (directory == null) return null;
    String newFileName = StringUtil.replace(newName, "'", "") + "." + FileUtilRt.getExtension(file.getName());
    VirtualFile existing = directory.findChild(newFileName);
    if (existing == null || existing.equals(file)) return null;
    return "File " + newFileName + " already exists in " + directory.getPresentableUrl();
  }
}
