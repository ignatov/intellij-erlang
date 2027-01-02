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

import com.intellij.execution.configurations.ConfigurationType;
import com.intellij.execution.configurations.RunConfiguration;
import com.intellij.execution.configurations.RuntimeConfigurationError;
import com.intellij.execution.configurations.RuntimeConfigurationException;
import com.intellij.execution.runners.ExecutionEnvironment;
import com.intellij.openapi.module.Module;
import com.intellij.openapi.options.SettingsEditor;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.psi.PsiFile;
import com.intellij.psi.search.GlobalSearchScope;
import com.intellij.util.containers.ContainerUtil;
import com.intellij.util.execution.ParametersListUtil;
import org.intellij.erlang.application.ui.ErlangRunConfigurationEditorForm;
import org.intellij.erlang.bif.ErlangBifTable;
import org.intellij.erlang.console.ErlangConsoleUtil;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.ErlangModule;
import org.intellij.erlang.runconfig.ErlangModuleBasedConfiguration;
import org.intellij.erlang.runconfig.ErlangRunConfigurationBase;
import org.intellij.erlang.runconfig.ErlangRunningState;
import org.intellij.erlang.utils.ErlangModulesUtil;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.io.File;
import java.util.List;

public class ErlangApplicationConfiguration extends ErlangRunConfigurationBase<ErlangApplicationRunningState> {
  private String myParams = "";
  private String myModuleAndFunction = "";
  private String myErlFlags = "";
  private boolean myStopErlang = true;
  private boolean myUseTestCodePath;

  public ErlangApplicationConfiguration(Project project, String name, ConfigurationType configurationType) {
    super(name, new ErlangModuleBasedConfiguration(project), configurationType.getConfigurationFactories()[0]);
  }

  @NotNull
  @Override
  public SettingsEditor<? extends RunConfiguration> getConfigurationEditor() {
    return new ErlangRunConfigurationEditorForm(getProject());
  }

  @Override
  protected ErlangApplicationRunningState newRunningState(ExecutionEnvironment env, Module module) {
    return new ErlangApplicationRunningState(env, module, this);
  }

  @Override
  public boolean isUseTestCodePath() {
    return myUseTestCodePath;
  }

  public void setUseTestCodePath(boolean useTestCodePath) {
    myUseTestCodePath = useTestCodePath;
  }

  public String getParams() {
    return myParams;
  }

  public void setParams(String params) {
    this.myParams = params;
  }

  public String getModuleAndFunction() {
    return myModuleAndFunction;
  }

  public void setModuleAndFunction(String moduleAndFunction) {
    myModuleAndFunction = moduleAndFunction;
  }

  public boolean isStopErlang() {
    return myStopErlang;
  }

  public void setStopErlang(boolean stopErlang) {
    myStopErlang = stopErlang;
  }

  public String getErlFlags() {
    return myErlFlags;
  }

  public void setErlFlags(String erlFlags) {
    myErlFlags = erlFlags;
  }

  @Override
  public void checkConfiguration() throws RuntimeConfigurationException {
    super.checkConfiguration();
    ErlangModuleBasedConfiguration configurationModule = getConfigurationModule();
    Module module = configurationModule.getModule();
    if (module == null) return;

    if (StringUtil.isEmpty(myModuleAndFunction)) {
      throw new RuntimeConfigurationError("Module and function aren't specified");
    }

    ErlangRunningState.ErlangEntryPoint entryPoint = ErlangRunningState.ErlangEntryPoint.fromModuleAndFunction(myModuleAndFunction, myParams);
    if (entryPoint == null) throw new RuntimeConfigurationError("Invalid module and function entry point");

    ErlangModule erlangModule = ErlangModulesUtil.getErlangModule(getProject(), entryPoint.getModuleName(), GlobalSearchScope.moduleScope(module));
    if (erlangModule == null) {
      erlangModule = ErlangModulesUtil.getErlangModule(getProject(), entryPoint.getModuleName(), GlobalSearchScope.moduleWithDependenciesAndLibrariesScope(module));
    }
    if (erlangModule == null) {
      if (hasCompiledModuleInCodePath(module, entryPoint.getModuleName())) return;
      throw new RuntimeConfigurationError("Invalid module name '" + entryPoint.getModuleName() + "'");
    }

    PsiFile containingFile = erlangModule.getContainingFile();
    assert containingFile instanceof ErlangFile;
    int arity = entryPoint.getArgsList().size();
    if (ErlangBifTable.MODULE_INFO.equals(entryPoint.getFunctionName()) && (arity == 0 || arity == 1)) return;

    ErlangFunction function = ContainerUtil.find(((ErlangFile) containingFile).getFunctions(), f ->
      f.getArity() == arity && entryPoint.getFunctionName().equals(ErlangApplicationRunConfigurationProducer.functionName(f)));
    if (function == null) {
      throw new RuntimeConfigurationError("Module '" + entryPoint.getModuleName() + "' doesn't contain function '"
        + entryPoint.getFunctionName() + "' with " + entryPoint.getArgsList().size() + " arguments");
    }
    if (!function.isExported()) {
      throw new RuntimeConfigurationError("Function '" + entryPoint.getFunctionName() + "/" + arity
        + "' is not exported from module '" + entryPoint.getModuleName() + "'");
    }
  }

  private boolean hasCompiledModuleInCodePath(@NotNull Module module, @NotNull String moduleName) {
    if (moduleName.isEmpty() || moduleName.contains("/") || moduleName.contains("\\") || moduleName.equals(".") || moduleName.equals("..")) {
      return false;
    }
    String beamFileName = moduleName + ".beam";
    String baseDir = StringUtil.isEmpty(getWorkDirectory()) ? getProject().getBasePath() : getWorkDirectory();
    if (hasBeamInFlags(ParametersListUtil.parse(StringUtil.notNullize(myErlFlags)), baseDir, beamFileName)) {
      return true;
    }
    return hasBeamInFlags(ErlangConsoleUtil.getCodePath(module, myUseTestCodePath), null, beamFileName);
  }

  private static boolean hasBeamInFlags(@NotNull List<String> flags, @Nullable String baseDir, @NotNull String beamFileName) {
    boolean expectDir = false;
    for (String flag : flags) {
      if ("-extra".equals(flag)) break;
      if ("-pa".equals(flag) || "-pz".equals(flag)) {
        expectDir = true;
      }
      else if (expectDir) {
        if (flag.startsWith("-") || flag.startsWith("+")) {
          expectDir = false;
        }
        else {
          File dir = new File(flag);
          if (!dir.isAbsolute() && baseDir != null) {
            dir = new File(baseDir, flag);
          }
          if (new File(dir, beamFileName).isFile()) {
            return true;
          }
        }
      }
    }
    return false;
  }
}
