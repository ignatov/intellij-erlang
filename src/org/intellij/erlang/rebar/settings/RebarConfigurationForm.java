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

package org.intellij.erlang.rebar.settings;

import com.intellij.openapi.actionSystem.AnActionEvent;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.application.ModalityState;
import com.intellij.openapi.application.ReadAction;
import com.intellij.openapi.fileChooser.FileChooserDescriptorFactory;
import com.intellij.openapi.project.DumbAwareAction;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.ui.TextFieldWithBrowseButton;
import com.intellij.openapi.util.Pair;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.ui.DocumentAdapter;
import com.intellij.ui.components.AnActionLink;
import com.intellij.util.EnvironmentUtil;
import com.intellij.util.download.DownloadableFileDescription;
import com.intellij.util.download.DownloadableFileService;
import com.intellij.util.download.FileDownloader;
import org.intellij.erlang.jps.rebar.RebarScriptUtil;
import org.intellij.erlang.rebar.runner.RebarRunningStateUtil;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangUiUtil;
import org.intellij.erlang.utils.ExtProcessUtil;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;
import org.jetbrains.annotations.VisibleForTesting;

import javax.swing.*;
import javax.swing.event.DocumentEvent;
import java.awt.*;
import java.io.File;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

public class RebarConfigurationForm {
  // As long as the check of the Erlang SDK version: a cold start of rebar on a busy Windows machine can take more than 3 seconds.
  private static final int VERSION_CHECK_TIMEOUT = 10 * 1000;

  private JPanel myPanel;
  private TextFieldWithBrowseButton myRebarPathSelector;
  private JTextField myRebarVersionText;
  private JPanel myLinkContainer;
  @Nullable private Project myProject;
  private int myCheckCount;

  public RebarConfigurationForm() {
    ErlangUiUtil.addBrowseFolderListener(myRebarPathSelector, "Select Rebar Executable", "", null,
                                         FileChooserDescriptorFactory.singleFile());
    myRebarPathSelector.getTextField().getDocument().addDocumentListener(new DocumentAdapter() {
      @Override
      protected void textChanged(@NotNull DocumentEvent documentEvent) {
        checkPath();
      }
    });

    ApplicationManager.getApplication().executeOnPooledThread(() -> {
      String rebarPath = RebarRunningStateUtil.getRebarPath(null);
      if (getPath().isEmpty()) {
        ApplicationManager.getApplication().invokeLater(() -> setPath(rebarPath));
      }
    });
  }

  // The version check uses this project's Erlang SDK to run the rebar script.
  public void setProject(@Nullable Project project) {
    myProject = project;
  }

  public void setPath(@NotNull String rebarPath) {
    if (!myRebarPathSelector.getText().equals(rebarPath)) {
      myRebarPathSelector.setText(rebarPath);
      checkPath();
    }
  }

  @NotNull
  public String getPath() {
    return myRebarPathSelector.getText();
  }

  public boolean isPathValid() {
    return myRebarVersionText.getText().startsWith("rebar");
  }

  // Each change of the path starts a new check; the version of the previous path is cleared, and the result of
  // an earlier check that ends later is dropped.
  private void checkPath() {
    int check = ++myCheckCount;
    myRebarVersionText.setText("");
    validateRebarPath(myRebarPathSelector.getText(), myProject, s -> {
      if (check == myCheckCount) {
        myRebarVersionText.setText(s);
      }
    });
  }

  @VisibleForTesting
  static void validateRebarPath(String rebarPath, @Nullable Project project, Consumer<String> consumer) {
    ApplicationManager.getApplication().executeOnPooledThread(
      () -> {
        // Since JDK 25 the empty path is the current directory, so it must not get to the checks of the file below.
        if (StringUtil.isEmptyOrSpaces(rebarPath)) {
          updateUI(consumer, "N/A");
          return;
        }
        File rebarFile = new File(rebarPath);
        if (!rebarFile.exists()) {
          updateUI(consumer, "File " + rebarPath + " not found");
          return;
        }
        if (rebarFile.isDirectory()) {
          updateUI(consumer, "Path " + rebarPath + " is a directory, not a file");
          return;
        }

        String absoluteRebarPath = rebarFile.getAbsolutePath();
        String sdkPath = project != null ?
                         ReadAction.computeBlocking(() -> project.isDisposed() ? null : ErlangSdkType.getSdkPath(project)) : null;
        Map<String, String> environment = Collections.emptyMap();
        if (sdkPath != null && !RebarScriptUtil.isEscript(absoluteRebarPath)) {
          // As in the run configurations, a script that runs erl, such as the one of `rebar3 local install`, runs the SDK's.
          environment = Map.of("PATH", RebarScriptUtil.getPathWithSdkFirst(sdkPath, EnvironmentUtil.getValue("PATH")));
        }
        // The check runs in the temp directory, so a path relative to the IDE's directory must be made absolute.
        ExtProcessUtil.ExtProcessOutput rebar =
          ExtProcessUtil.execAndGetFirstLine(VERSION_CHECK_TIMEOUT, environment, absoluteRebarPath, "--version");
        String version = rebar.getStdOut();

        if (version.startsWith("rebar")) {
          updateUI(consumer, version);
          return;
        }

        String escriptPath = RebarRunningStateUtil.findEscriptExecutable(project);
        ExtProcessUtil.ExtProcessOutput escript =
          ExtProcessUtil.execAndGetFirstLine(VERSION_CHECK_TIMEOUT, escriptPath, absoluteRebarPath, "--version");
        String versionWithEscript = escript.getStdOut();

        if (versionWithEscript.startsWith("rebar")) {
          updateUI(consumer, versionWithEscript);
          return;
        }

        String rebarErr = rebar.getStdErr();
        if (StringUtil.isNotEmpty(rebarErr)) {
          updateUI(consumer, "Error: " + rebarErr);
          return;
        }

        String escriptErr = escript.getStdErr();
        if (StringUtil.isNotEmpty(escriptErr)) {
          updateUI(consumer, "Escript Error: " + escriptErr);
          return;
        }

        updateUI(consumer, "No version output from " + rebarPath);
      });
  }

  private static void updateUI(Consumer<String> consumer, String errMessage) {
    ApplicationManager.getApplication().invokeLater(() -> consumer.accept(errMessage), ModalityState.any());
  }

  private void createUIComponents() {
    myLinkContainer = new JPanel(new BorderLayout());
    myLinkContainer.add(createLink("Download the latest Rebar 3", "https://s3.amazonaws.com/rebar3/rebar3", "rebar3"), BorderLayout.NORTH);
    myLinkContainer.add(createLink("Download the latest Rebar", "https://github.com/rebar/rebar/wiki/rebar", "rebar"), BorderLayout.CENTER);
  }

  @NotNull
  private AnActionLink createLink(@NotNull String title, final @NotNull String url, final @NotNull String fileName) {
    return new AnActionLink(title, new DownloadRebarAction(url, fileName));
  }

  private class DownloadRebarAction extends DumbAwareAction {
    private final @NotNull String myUrl;
    private final @NotNull String myFileName;

    public DownloadRebarAction(@NotNull String url, @NotNull String fileName) {
      myUrl = url;
      myFileName = fileName;
    }

    @Override
    public void actionPerformed(@NotNull AnActionEvent e) {
      DownloadableFileService service = DownloadableFileService.getInstance();
      DownloadableFileDescription rebar = service.createFileDescription(myUrl, myFileName);
      FileDownloader downloader = service.createDownloader(Collections.singletonList(rebar), myFileName);
      List<Pair<VirtualFile, DownloadableFileDescription>> pairs = downloader.downloadWithProgress(null, getEventProject(e), myLinkContainer);
      if (pairs != null) {
        for (Pair<VirtualFile, DownloadableFileDescription> pair : pairs) {
          try {
            String path = pair.first.getCanonicalPath();
            if (path != null) {
              FileUtil.setExecutable(new File(path));
              myRebarPathSelector.setText(path);
              checkPath();
            }
          }
          catch (Exception ignore) {
          }
        }
      }
    }
  }
}
