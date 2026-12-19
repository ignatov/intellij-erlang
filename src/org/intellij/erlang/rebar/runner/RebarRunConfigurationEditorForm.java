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

package org.intellij.erlang.rebar.runner;

import com.intellij.application.options.ModulesComboBox;
import com.intellij.execution.configuration.EnvironmentVariablesComponent;
import com.intellij.openapi.module.Module;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.ui.TextFieldWithBrowseButton;
import org.intellij.erlang.module.ErlangModuleType;
import org.intellij.erlang.runconfig.ui.ErlangSettingsEditor;
import org.intellij.erlang.sdk.ErlangSystemUtil;
import org.intellij.erlang.utils.ErlangUiUtil;
import org.jetbrains.annotations.NotNull;

import javax.swing.*;

final class RebarRunConfigurationEditorForm extends ErlangSettingsEditor<RebarRunConfigurationBase> {
  private JPanel myComponent;
  private JTextField myCommandText;
  private JCheckBox myRunInModuleCheckBox;
  private ModulesComboBox myModulesComboBox;
  private TextFieldWithBrowseButton myWorkingDirectoryComponent;
  private JCheckBox mySkipDependenciesCheckBox;
  private EnvironmentVariablesComponent myEnvironmentVariablesComponent;

  RebarRunConfigurationEditorForm(@NotNull Project project) {
    super(project);
    myRunInModuleCheckBox.addActionListener(e -> myModulesComboBox.setEnabled(myRunInModuleCheckBox.isSelected()));
    myModulesComboBox.setVisible(!ErlangSystemUtil.isSmallIde());
    myRunInModuleCheckBox.setVisible(!ErlangSystemUtil.isSmallIde());
    ErlangUiUtil.installWorkingDirectoryChooser(myWorkingDirectoryComponent, project);
  }

  @Override
  protected void resetEditorFrom(@NotNull RebarRunConfigurationBase configuration) {
    myCommandText.setText(configuration.getCommand());
    myWorkingDirectoryComponent.setText(configuration.getWorkingDirectory());
    mySkipDependenciesCheckBox.setSelected(configuration.isSkipDependencies());
    myEnvironmentVariablesComponent.setEnvData(configuration.getEnvData());
    Module module = null;
    if (!ErlangSystemUtil.isSmallIde()) {
      myModulesComboBox.fillModules(configuration.getProject(), ErlangModuleType.getInstance());
      module = configuration.getConfigurationModule().getModule();
    }
    if (module != null) {
      setRunInModuleSelected(true);
      myModulesComboBox.setSelectedModule(module);
    }
    else {
      setRunInModuleSelected(false);
    }
  }

  @Override
  protected void applyEditorTo(@NotNull RebarRunConfigurationBase rebarRunConfiguration) {
    rebarRunConfiguration.setCommand(myCommandText.getText());
    rebarRunConfiguration.setWorkingDirectory(myWorkingDirectoryComponent.getText());
    rebarRunConfiguration.setSkipDependencies(mySkipDependenciesCheckBox.isSelected());
    rebarRunConfiguration.setEnvData(myEnvironmentVariablesComponent.getEnvData());
    Module selectedModule = myRunInModuleCheckBox.isSelected() ? myModulesComboBox.getSelectedModule() : null;
    rebarRunConfiguration.setModule(selectedModule);
  }

  @NotNull
  @Override
  protected JComponent createEditor() {
    return myComponent;
  }

  @Override
  protected void disposeEditor() {
    myComponent.setVisible(false);
  }

  private void setRunInModuleSelected(boolean value) {
    if (value) {
      if (!myRunInModuleCheckBox.isSelected()) {
        myRunInModuleCheckBox.doClick();
      }
    }
    else {
      if (myRunInModuleCheckBox.isSelected()) {
        myRunInModuleCheckBox.doClick();
      }
    }
  }

  private void createUIComponents() {
    myEnvironmentVariablesComponent = createEnvironmentVariablesComponent();
  }
}
