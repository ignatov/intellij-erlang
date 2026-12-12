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

import com.intellij.openapi.project.Project;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.roots.JdkOrderEntry;
import com.intellij.openapi.roots.LibraryOrderEntry;
import com.intellij.openapi.roots.OrderEntry;
import com.intellij.openapi.roots.OrderRootType;
import com.intellij.openapi.roots.ProjectFileIndex;
import com.intellij.openapi.roots.ProjectRootManager;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.util.PsiTreeUtil;
import org.intellij.erlang.bif.ErlangBifTable;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.sdk.ErlangSdkForSmallIdes;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

public final class ElementDocProviderFactory {
  private ElementDocProviderFactory() {
  }

  @Nullable
  static ElementDocProvider create(@NotNull PsiElement psiElement) {
    return create(psiElement, null);
  }

  /**
   * @param context the element at the caret, used to pick the macro definition that applies at a macro use
   */
  @Nullable
  static ElementDocProvider create(@NotNull PsiElement psiElement, @Nullable PsiElement context) {
    Project project = psiElement.getProject();
    if (psiElement instanceof ErlangModule erlangModule) {
      VirtualFile virtualFile = getVirtualFile(psiElement);
      if (virtualFile == null) return null;
      if (isFileFromErlangSdk(project, psiElement, virtualFile)) {
        return new ErlangSdkModuleDocProvider(project, virtualFile);
      }
      return new ErlangModuleDocProvider(erlangModule);
    }
    else if (psiElement instanceof ErlangFunction erlangFunction) {
      VirtualFile virtualFile = getVirtualFile(psiElement);
      if (virtualFile == null) return null;
      if (isFileFromErlangSdk(project, psiElement, virtualFile)) {
        return new ErlangSdkFunctionDocProvider(project, erlangFunction.getName(), erlangFunction.getArity(), virtualFile);
      }
      return new ErlangFunctionDocProvider(erlangFunction);
    }
    else if (psiElement instanceof ErlangTypeDefinition typeDefinition) {
      VirtualFile virtualFile = getVirtualFile(psiElement);
      if (virtualFile == null) return null;
      if (isFileFromErlangSdk(project, psiElement, virtualFile)) {
        return new ErlangSdkTypeDocProvider(project, virtualFile, typeDefinition.getName(), typeDefinition.getArity());
      }
      return null; // TODO implement TypeDocProvider
    }
    else if (psiElement instanceof ErlangMacrosDefinition macrosDefinition) {
      return new ErlangMacroDocProvider(macrosDefinition, context);
    }
    else {
      ErlangGlobalFunctionCallExpression erlGlobalFunctionCall = PsiTreeUtil.getParentOfType(
        psiElement, ErlangGlobalFunctionCallExpression.class);
      if (erlGlobalFunctionCall != null) {
        ErlangModuleRef moduleRef = erlGlobalFunctionCall.getModuleRef();
        String moduleName = moduleRef.getText();
        ErlangFunctionCallExpression erlFunctionCall = erlGlobalFunctionCall.getFunctionCallExpression();
        String functionName = erlFunctionCall.getName();
        int arity = erlFunctionCall.getArgumentList().getExpressionList().size();
        if (ErlangBifTable.isBif(moduleName, functionName, arity)) {
          PsiElement tentativeErlangModule = moduleRef.getReference().resolve();
          if (tentativeErlangModule instanceof ErlangModule) {
            VirtualFile virtualFile = getVirtualFile(tentativeErlangModule);
            if (virtualFile != null) {
              return new ErlangSdkFunctionDocProvider(project, functionName, arity, virtualFile);
            }
          }
        }
      }
    }
    return null;
  }

  private static boolean isFileFromErlangSdk(@NotNull Project project, @NotNull PsiElement psiElement, @NotNull VirtualFile virtualFile) {
    VirtualFile[] sdkSourceRoots = getErlangSdkSourceRoots(project, virtualFile);
    for (VirtualFile sdkSourceRoot : sdkSourceRoots) {
      if (virtualFile.getPath().startsWith(sdkSourceRoot.getPath())) {
        return ErlangSdkDocProviderBase.hasDocumentationPage(psiElement.getContainingFile(), virtualFile, sdkSourceRoots);
      }
    }
    return false;
  }

  /**
   * The source roots of the Erlang SDK the file belongs to: the SDK of its module, or the "Erlang SDK" library of the
   * non-IDEA IDEs, else the project SDK.
   */
  private static VirtualFile @NotNull [] getErlangSdkSourceRoots(@NotNull Project project, @NotNull VirtualFile virtualFile) {
    for (OrderEntry entry : ProjectFileIndex.getInstance(project).getOrderEntriesForFile(virtualFile)) {
      if (entry instanceof JdkOrderEntry jdkEntry) {
        Sdk sdk = jdkEntry.getJdk();
        if (sdk != null && sdk.getSdkType() == ErlangSdkType.getInstance()) {
          return sdk.getRootProvider().getFiles(OrderRootType.SOURCES);
        }
      }
      else if (ErlangSdkForSmallIdes.isSdkLibrary(entry)) {
        return ((LibraryOrderEntry) entry).getRootFiles(OrderRootType.CLASSES);
      }
    }
    Sdk projectSdk = ProjectRootManager.getInstance(project).getProjectSdk();
    return projectSdk == null ? VirtualFile.EMPTY_ARRAY : projectSdk.getRootProvider().getFiles(OrderRootType.SOURCES);
  }

  @Nullable
  private static VirtualFile getVirtualFile(@NotNull PsiElement psiElement) {
    PsiFile containingFile = psiElement.getContainingFile();
    return containingFile == null ? null : containingFile.getVirtualFile();
  }
}
