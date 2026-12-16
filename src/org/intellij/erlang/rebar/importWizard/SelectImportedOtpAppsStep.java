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

package org.intellij.erlang.rebar.importWizard;

import com.intellij.ide.util.ElementsChooser;
import com.intellij.ide.util.projectWizard.WizardContext;
import com.intellij.openapi.options.ConfigurationException;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.openapi.vfs.VfsUtilCore;
import com.intellij.projectImport.SelectImportedProjectsStep;
import org.intellij.erlang.icons.ErlangIcons;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import javax.swing.*;
import java.io.File;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

final class SelectImportedOtpAppsStep extends SelectImportedProjectsStep<ImportedOtpApp> {
  private final Set<String> myDuplicateModuleNames = new HashSet<>();

  public SelectImportedOtpAppsStep(@NotNull WizardContext context) {
    super(context);
    fileChooser.addElementsMarkListener((ElementsChooser.ElementsMarkListener<ImportedOtpApp>) (importedOtpApp, isMarked) -> {
      evalDuplicates();
      fileChooser.repaint();
    });
  }

  @Override
  public void updateStep() {
    super.updateStep();
    evalDuplicates();
  }

  @Override
  public boolean validate() throws ConfigurationException {
    if (!super.validate()) {
      return false;
    }
    if (!myDuplicateModuleNames.isEmpty()) {
      List<String> sortedNames = new ArrayList<>(myDuplicateModuleNames);
      Collections.sort(sortedNames);
      String names = StringUtil.join(sortedNames, ", ");
      String message = sortedNames.size() == 1
        ? "Duplicate OTP application selected: " + names + ". Deselect duplicate entries to continue."
        : "Duplicate OTP applications selected: " + names + ". Deselect duplicate entries to continue.";
      throw new ConfigurationException(message, "Duplicate OTP Applications");
    }
    return true;
  }

  public void autoResolveConflicts() {
    Set<String> seenAppNames = new HashSet<>();
    for (ImportedOtpApp selectedOtpApp : fileChooser.getMarkedElements()) {
      if (!seenAppNames.add(selectedOtpApp.getName())) {
        fileChooser.setElementMarked(selectedOtpApp, false);
      }
    }
  }

  @Override
  protected String getElementText(@NotNull ImportedOtpApp app) {
    String projectFileDirectory = getWizardContext().getProjectFileDirectory();
    String relativePath = FileUtil.getRelativePath(new File(projectFileDirectory), VfsUtilCore.virtualToIoFile(app.getRoot()));
    return ".".equals(relativePath) ? relativePath + " (" + app.getName() + ")" : StringUtil.notNullize(relativePath, "");
  }

  @Nullable
  @Override
  protected Icon getElementIcon(@NotNull ImportedOtpApp importedOtpApp) {
    return myDuplicateModuleNames.contains(importedOtpApp.getName())
      ? ErlangIcons.REBAR_MODULE_CONFLICT : null;
  }

  private void evalDuplicates() {
    List<ImportedOtpApp> selectedOtpApps = fileChooser.getMarkedElements();
    Set<String> contains = new HashSet<>(selectedOtpApps.size());
    myDuplicateModuleNames.clear();
    for (ImportedOtpApp importedOtpApp : selectedOtpApps) {
      if (!contains.add(importedOtpApp.getName())) {
        myDuplicateModuleNames.add(importedOtpApp.getName());
      }
    }
  }
}
