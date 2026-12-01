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

package org.intellij.erlang.application;

import com.intellij.execution.actions.ConfigurationContext;
import com.intellij.execution.configurations.ConfigurationFactory;
import com.intellij.openapi.module.Module;
import com.intellij.openapi.module.ModuleUtilCore;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.util.PsiTreeUtil;
import org.intellij.erlang.ErlangTypes;
import org.intellij.erlang.macrolayer.ErlangMacroLayer;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.ErlangFunctionClause;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.intellij.erlang.runconfig.ErlangDebuggableRunConfigurationProducer;
import org.intellij.erlang.runconfig.ErlangRunningState;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.List;

public class ErlangApplicationRunConfigurationProducer extends ErlangDebuggableRunConfigurationProducer<ErlangApplicationConfiguration> {
  @NotNull
  @Override
  public ConfigurationFactory getConfigurationFactory() {
    return ErlangApplicationRunConfigurationType.getInstance().getConfigurationFactories()[0];
  }

  @Override
  protected boolean setupConfigurationFromContextImpl(@NotNull ErlangApplicationConfiguration configuration,
                                                      @NotNull  ConfigurationContext context,
                                                      @NotNull PsiElement psiElement) {
    ErlangFunction function = enclosingFunction(psiElement);
    PsiFile containingFile = psiElement.getContainingFile();

    if (!(containingFile instanceof ErlangFile) || function == null ||
      ErlangPsiImplUtil.isEunitTestFunction(function) ||
      ErlangPsiImplUtil.isPrivateFunction(containingFile, function)) {
      return false;
    }

    Module module = ModuleUtilCore.findModuleForPsiElement(psiElement);
    VirtualFile vFile = containingFile.getVirtualFile();
    if (vFile == null) return false;

    String moduleName = vFile.getNameWithoutExtension();
    String functionName = functionName(function);

    configuration.setModuleAndFunction(moduleNameAndFunction(moduleName, functionName));
    configuration.setName(moduleName + "." + function.getName());
    configuration.setModule(module);
    configuration.setUseTestCodePath(module != null && module.getModuleTestsWithDependentsScope().contains(vFile));

    return true;
  }

  @Override
  public boolean isConfigurationFromContextImpl(@NotNull ErlangApplicationConfiguration configuration,
                                                @NotNull ConfigurationContext context,
                                                @NotNull PsiElement psiElement) {
    ErlangFunction function = enclosingFunction(psiElement);
    PsiFile containingFile = psiElement.getContainingFile();
    VirtualFile vFile = containingFile != null ? containingFile.getVirtualFile() : null;
    if (function == null || vFile == null) return false;

    return StringUtil.equals(configuration.getModuleAndFunction(),
      moduleNameAndFunction(vFile.getNameWithoutExtension(), functionName(function)));
  }

  /**
   * The function around the element; for the rest of a form that the parser's recovery split ({@code setup?PAR, hello().}),
   * the function where that form starts. A function after a form that is only unfinished or broken is its own.
   */
  @Nullable
  private static ErlangFunction enclosingFunction(@NotNull PsiElement psiElement) {
    ErlangFunction function = PsiTreeUtil.getParentOfType(psiElement, ErlangFunction.class, false);
    PsiFile file = psiElement.getContainingFile();
    ErlangFunction start = function;
    while (start != null && start.getParent() == file && ErlangMacroLayer.continuesASplitForm(start)) {
      PsiElement prev = PsiTreeUtil.skipWhitespacesAndCommentsBackward(start);
      // the form was split at a macro use only when the piece before is a function that uses a macro, and either the
      // piece is no complete function (hello(). after setup?PAR,) or the piece before never got its body (foo(X) when X ?GT 1,)
      if (!(prev instanceof ErlangFunction before) || !usesMacro(before) || hasBody(start) && hasBody(before)) return function;
      start = before;
    }
    return start;
  }

  private static boolean hasBody(@NotNull ErlangFunction function) {
    List<ErlangFunctionClause> clauses = function.getFunctionClauseList();
    return !clauses.isEmpty() && clauses.get(clauses.size() - 1).getClauseBody() != null;
  }

  private static boolean usesMacro(@NotNull PsiElement element) {
    return !PsiTreeUtil.processElements(element, e -> e.getNode().getElementType() != ErlangTypes.ERL_QMARK);
  }

  @NotNull
  public static String functionName(@NotNull ErlangFunction function) {
    return ErlangRunningState.atomName(function.getName());
  }

  @NotNull
  private static String moduleNameAndFunction(@NotNull String moduleName, @NotNull String functionName) {
    return ErlangRunningState.quotedAtom(moduleName) + " " + ErlangRunningState.quotedAtom(functionName);
  }
}
