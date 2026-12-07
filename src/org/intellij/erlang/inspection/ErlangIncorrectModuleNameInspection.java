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

package org.intellij.erlang.inspection;

import com.intellij.codeInsight.intention.preview.IntentionPreviewInfo;
import com.intellij.codeInspection.LocalInspectionToolSession;
import com.intellij.codeInspection.LocalQuickFix;
import com.intellij.codeInspection.ProblemDescriptor;
import com.intellij.codeInspection.ProblemsHolder;
import com.intellij.openapi.application.WriteAction;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.util.io.FileUtilRt;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.util.PsiTreeUtil;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.psi.ErlangCompositeElement;
import org.intellij.erlang.psi.ErlangModule;
import org.intellij.erlang.psi.ErlangVisitor;
import org.intellij.erlang.psi.impl.ErlangElementFactory;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.intellij.erlang.statistics.ErlangUsageCounters;
import org.jetbrains.annotations.NotNull;

import java.io.IOException;

public class ErlangIncorrectModuleNameInspection extends ErlangInspectionBase {
  @NotNull
  @Override
  protected ErlangVisitor buildErlangVisitor(@NotNull final ProblemsHolder holder,
                                             @NotNull LocalInspectionToolSession session) {
    return new ErlangVisitor() {
      @Override
      public void visitModule(@NotNull ErlangModule o) {
        if (o.getContainingFile().getFileType() != ErlangFileType.MODULE) return;
        String ext = FileUtilRt.getExtension(o.getContainingFile().getName());
        String withoutExtension = FileUtil.getNameWithoutExtension(o.getContainingFile().getName());
        String moduleName = StringUtil.replace(o.getName(), "'", "");
        ErlangCompositeElement atom = o.getQAtom();
        if (atom != null && !StringUtil.equals(moduleName, withoutExtension)) {
          holder.registerProblem(atom, "Module with name '" + moduleName + "' should be declared in a file named '" +
                                       moduleName + "." + ext + "'.",
                                 new ErlangRenameModuleFix(withoutExtension),
                                 new ErlangRenameFileFix()
          );
        }

      }
    };
  }

  private static class ErlangRenameModuleFix implements LocalQuickFix {
    private final String myNewName;

    public ErlangRenameModuleFix(@NotNull String newName) {
      myNewName = newName;
    }

    @NotNull
    @Override
    public String getName() {
      return "Rename module";
    }

    @NotNull
    @Override
    public String getFamilyName() {
      return "Rename module";
    }

    @Override
    public void applyFix(@NotNull Project project, @NotNull ProblemDescriptor problemDescriptor) {
      ErlangUsageCounters.countQuickFix(project, getClass());
      ErlangModule module = PsiTreeUtil.getParentOfType(problemDescriptor.getPsiElement(), ErlangModule.class);
      if (module == null) return;
      ErlangPsiImplUtil.renameQAtom(module.getQAtom(), sanitize(project));
    }

    @NotNull
    private String sanitize(@NotNull Project project) {
      try {
        ErlangElementFactory.createAtomFromText(project, myNewName);
        return myNewName;
      }
      catch (Exception e) {
        return "'" + myNewName + "'";
      }
    }
  }

  private static class ErlangRenameFileFix implements LocalQuickFix {
    @NotNull
    @Override
    public String getName() {
      return "Rename file";
    }

    @NotNull
    @Override
    public String getFamilyName() {
      return "Rename containing file";
    }

    @Override
    public void applyFix(@NotNull Project project, @NotNull ProblemDescriptor problemDescriptor) {
      ErlangUsageCounters.countQuickFix(project, getClass());
      ErlangModule module = PsiTreeUtil.getParentOfType(problemDescriptor.getPsiElement(), ErlangModule.class);
      if (module == null) return;
      try {
        WriteAction.run(() -> {
          VirtualFile virtualFile = module.getContainingFile().getVirtualFile();
          if (virtualFile != null) {
            virtualFile.rename(problemDescriptor, newFileName(module));
          }
        });
      }
      catch (IOException ignored) {
      }
    }

    @Override
    public @NotNull IntentionPreviewInfo generatePreview(@NotNull Project project,
                                                         @NotNull ProblemDescriptor previewDescriptor) {
      ErlangModule module = PsiTreeUtil.getParentOfType(previewDescriptor.getPsiElement(), ErlangModule.class);
      if (module == null) return IntentionPreviewInfo.EMPTY;
      return IntentionPreviewInfo.rename(module.getContainingFile().getOriginalFile(), newFileName(module));
    }

    @NotNull
    private static String newFileName(@NotNull ErlangModule module) {
      String extension = FileUtilRt.getExtension(module.getContainingFile().getName());
      return StringUtil.replace(module.getName(), "'", "") + "." + extension;
    }
  }
}
