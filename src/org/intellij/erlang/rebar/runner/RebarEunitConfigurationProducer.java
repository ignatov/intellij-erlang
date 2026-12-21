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

package org.intellij.erlang.rebar.runner;

import com.intellij.execution.actions.ConfigurationContext;
import com.intellij.execution.actions.LazyRunConfigurationProducer;
import com.intellij.execution.configurations.ConfigurationFactory;
import com.intellij.openapi.module.Module;
import com.intellij.openapi.roots.ModuleRootManager;
import com.intellij.openapi.util.Ref;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiElement;
import org.intellij.erlang.eunit.ErlangTestRunConfigProducersUtil;
import org.intellij.erlang.eunit.ErlangUnitTestElementUtil;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.Collection;

public class RebarEunitConfigurationProducer extends LazyRunConfigurationProducer<RebarEunitRunConfiguration> {
  @NotNull
  @Override
  public ConfigurationFactory getConfigurationFactory() {
    return RebarEunitRunConfigurationType.getInstance().getConfigurationFactories()[0];
  }

  @Override
  protected boolean setupConfigurationFromContext(@NotNull RebarEunitRunConfiguration configuration,
                                                  @NotNull ConfigurationContext context,
                                                  Ref<PsiElement> sourceElement) {
    PsiElement psiElement = sourceElement.get();
    if (psiElement == null || !psiElement.isValid()) {
      return false;
    }
    VirtualFile rebarDir = ErlangTestRunConfigProducersUtil.findRebarConfigDirectory(context, psiElement);
    if (rebarDir == null) {
      return false;
    }

    Collection<ErlangFunction> functions = ErlangUnitTestElementUtil.findFunctionTestElements(psiElement);
    Collection<ErlangFile> suites = ErlangUnitTestElementUtil.findFileTestElements(context.getProject(), context.getDataContext());
    String command = RebarEunitConfigurationUtil.createDefaultRebarCommand(suites, functions, true);

    if (command.isEmpty()) return false;

    Module module = context.getModule();
    configuration.setModule(module);
    configuration.setWorkingDirectory(isDefaultModuleWorkingDirectory(module, rebarDir) ? "" : rebarDir.getPath());
    configuration.setCommand(command);
    configuration.setSkipDependencies(true);
    configuration.setName(createConfigurationName(functions, suites));

    return true;
  }

  @Override
  public boolean isConfigurationFromContext(@NotNull RebarEunitRunConfiguration configuration, ConfigurationContext context) {
    PsiElement psiElement = context.getPsiLocation();
    if (psiElement == null || !psiElement.isValid()) {
      return false;
    }
    VirtualFile rebarDir = ErlangTestRunConfigProducersUtil.findRebarConfigDirectory(context, psiElement);
    if (rebarDir == null) {
      return false;
    }

    Collection<ErlangFunction> functions = ErlangUnitTestElementUtil.findFunctionTestElements(psiElement);
    Collection<ErlangFile> suites = ErlangUnitTestElementUtil.findFileTestElements(context.getProject(), context.getDataContext());
    String command = RebarEunitConfigurationUtil.createDefaultRebarCommand(suites, functions, true);
    // A configuration saved before rebar3 got its own options holds the rebar 2 command, which is still run correctly.
    String rebar2Command = RebarEunitConfigurationUtil.createDefaultRebarCommand(suites, functions, true, false);

    return (configuration.getCommand().equals(command) || configuration.getCommand().equals(rebar2Command)) &&
           configuration.isSkipDependencies() &&
           matchesWorkingDirectory(configuration, context.getModule(), rebarDir);
  }

  private static boolean matchesWorkingDirectory(@NotNull RebarEunitRunConfiguration configuration,
                                                 @Nullable Module contextModule,
                                                 @NotNull VirtualFile rebarDir) {
    String configuredDir = configuration.getWorkingDirectory();
    if (StringUtil.isNotEmpty(configuredDir)) {
      return FileUtil.pathsEqual(configuredDir, rebarDir.getPath());
    }
    if (configuration.getConfigurationModule().getModule() != null) {
      return FileUtil.pathsEqual(RebarRunningStateUtil.getWorkingDirectory(configuration), rebarDir.getPath());
    }
    String projectBasePath = configuration.getProject().getBasePath();
    if (StringUtil.isNotEmpty(projectBasePath) && FileUtil.pathsEqual(projectBasePath, rebarDir.getPath())) {
      return true;
    }
    return isDefaultModuleWorkingDirectory(contextModule, rebarDir);
  }

  private static boolean isDefaultModuleWorkingDirectory(@Nullable Module module, @NotNull VirtualFile rebarDir) {
    if (module == null) return false;
    VirtualFile[] contentRoots = ModuleRootManager.getInstance(module).getContentRoots();
    return contentRoots.length >= 1 && FileUtil.pathsEqual(contentRoots[0].getPath(), rebarDir.getPath());
  }

  private static String createConfigurationName(Collection<ErlangFunction> functions, Collection<ErlangFile> suites) {
    if (suites.isEmpty()) return "Rebar Eunit";

    VirtualFile virtualFile = suites.iterator().next().getVirtualFile();
    String firstModuleName = virtualFile != null ? virtualFile.getNameWithoutExtension() : "";
    String firstFuntionName = !functions.isEmpty() ? firstModuleName + ":" + functions.iterator().next().getName() : "";

    if (functions.size() == 1) return firstFuntionName;
    if (suites.size() == 1) return firstModuleName;
    if (functions.size() > 1) return firstFuntionName + " and " + (functions.size() - 1) + " more";

    return firstModuleName + " and " + (suites.size() - 1) + " more";
  }
}
