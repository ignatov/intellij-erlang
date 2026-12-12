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

package org.intellij.erlang.actions;

import com.intellij.execution.configurations.GeneralCommandLine;
import com.intellij.execution.process.OSProcessHandler;
import com.intellij.execution.process.ProcessEvent;
import com.intellij.execution.process.ProcessListener;
import com.intellij.notification.Notification;
import com.intellij.notification.NotificationType;
import com.intellij.notification.Notifications;
import com.intellij.openapi.actionSystem.ActionUpdateThread;
import com.intellij.openapi.actionSystem.AnAction;
import com.intellij.openapi.actionSystem.AnActionEvent;
import com.intellij.openapi.actionSystem.CommonDataKeys;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.diagnostic.Logger;
import com.intellij.openapi.editor.Document;
import com.intellij.openapi.project.DumbAware;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.util.io.FileUtilRt;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.openapi.vfs.LocalFileSystem;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiDocumentManager;
import com.intellij.psi.PsiFile;
import com.intellij.util.ExceptionUtil;
import org.intellij.erlang.emacs.EmacsSettings;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangExternalToolsConfigureAction;
import org.jetbrains.annotations.NotNull;

import java.io.File;

public class ErlangEmacsFormatAction extends AnAction implements DumbAware {
  private static final String NOTIFICATION_TITLE = "Reformat code with Emacs";
  private static final Logger LOG = Logger.getInstance(ErlangEmacsFormatAction.class);

  @Override
  public void update(AnActionEvent e) {
    PsiFile psiFile = e.getData(CommonDataKeys.PSI_FILE);
    boolean isErlang = psiFile instanceof ErlangFile;
    e.getPresentation().setEnabled(isErlang);
  }

  @Override
  public @NotNull ActionUpdateThread getActionUpdateThread() {
    return ActionUpdateThread.BGT;
  }

  @Override
  public void actionPerformed(AnActionEvent e) {
    final PsiFile psiFile = e.getData(CommonDataKeys.PSI_FILE);
    final Project project = getEventProject(e);
    if (project == null) return;
    if (!(psiFile instanceof ErlangFile)) return;
    final VirtualFile virtualFile = psiFile.getVirtualFile();
    if (virtualFile == null) return;

    final String groupId = StringUtil.notNullize(e.getPresentation().getText(), NOTIFICATION_TITLE);
    try {
      GeneralCommandLine commandLine = new GeneralCommandLine();
      String emacsPath = EmacsSettings.getInstance(project).getEmacsPath();
      if (emacsPath.isEmpty()) {
        Notifications.Bus.notify(
          new Notification(groupId, NOTIFICATION_TITLE, "Emacs executable path is empty",
          NotificationType.WARNING).addAction(new ErlangExternalToolsConfigureAction(project)), project);
        return;
      }
      commandLine.setExePath(emacsPath);
      commandLine.addParameters("--batch", "--eval");

      String sdkPath = ErlangSdkType.getSdkPath(project);

      if (StringUtil.isEmpty(sdkPath)) {
        Notifications.Bus.notify(
          new Notification(groupId, NOTIFICATION_TITLE, "Erlang project SDK is not configured",
            NotificationType.WARNING), project);
        return;
      }

      final File tmpFile = FileUtil.createTempFile("emacs", ".erl", true);
      VirtualFile virtualTmpFile = LocalFileSystem.getInstance().findFileByIoFile(tmpFile);
      if (virtualTmpFile == null) {
        Notifications.Bus.notify(
          new Notification(groupId, NOTIFICATION_TITLE, "Failed to create a temporary file",
            NotificationType.WARNING), project);
        return;
      }

      final Document document = PsiDocumentManager.getInstance(project).getDocument(psiFile);
      if (document == null) return;
      final long modificationStamp = document.getModificationStamp();
      final File inputFile = FileUtil.createTempFile("emacs-input", ".erl", true);
      FileUtil.writeToFile(inputFile, document.getText().getBytes(virtualFile.getCharset()));

      boolean exists = new File(sdkPath, "lib/erlang/lib").exists();

      String emacsCommand = "\n" +
        "(progn (find-file \"" + virtualFile.getCanonicalPath() + "\")\n" +
        "    (erase-buffer)\n" +
        "    (insert-file-contents \"" + FileUtil.toSystemIndependentName(inputFile.getPath()) + "\")\n" +
        "    (setq erlang-root-dir \"" + sdkPath + "\")\n" +
        "    (setq load-path (cons (car (file-expand-wildcards (concat erlang-root-dir \"/lib/" + (exists ? "erlang/lib/" : "") + "tools-*/emacs\")))\n" +
        "                          load-path))\n" +
        "    (require 'erlang-start)\n" +
        "    (erlang-mode)\n" +
        "    (erlang-indent-current-buffer)\n" +
        "    (delete-trailing-whitespace)\n" +
        "    (untabify (point-min) (point-max))\n" +
        "    (write-region (point-min) (point-max) \"" + virtualTmpFile.getCanonicalPath() + "\")\n" +
        "    (kill-emacs))";

      commandLine.addParameter(emacsCommand);


      final String commandLineString = commandLine.getCommandLineString();
      OSProcessHandler handler = new OSProcessHandler(commandLine.createProcess(), commandLineString);
      handler.addProcessListener(new ProcessListener() {
        @Override
        public void processTerminated(@NotNull ProcessEvent event) {
          ApplicationManager.getApplication().invokeLater(() -> {
            if (!virtualFile.isValid()) return;
            if (document.getModificationStamp() != modificationStamp) {
              Notifications.Bus.notify(new Notification(groupId, NOTIFICATION_TITLE,
                virtualFile.getName() + " was changed while Emacs was running; the Emacs result was not applied",
                NotificationType.WARNING), project);
              return;
            }
            try {
              final String emacsText = FileUtilRt.loadFile(tmpFile, true);
              if (StringUtil.isEmptyOrSpaces(emacsText)) {
                Notifications.Bus.notify(new Notification(groupId, NOTIFICATION_TITLE,
                  "Emacs returned an empty file",
                  NotificationType.WARNING), project);
                LOG.warn("Emacs returned an empty file:\n" + commandLineString);
                return;
              }
              PsiFile currentFile = PsiDocumentManager.getInstance(project).getPsiFile(document);
              WriteCommandAction.writeCommandAction(project, currentFile == null ? PsiFile.EMPTY_ARRAY : new PsiFile[]{currentFile})
                .withName(NOTIFICATION_TITLE)
                .run(() -> document.setText(emacsText));

              Notifications.Bus.notify(new Notification(groupId, NOTIFICATION_TITLE,
                virtualFile.getName() + " formatted with Emacs",
                NotificationType.INFORMATION), project);

            } catch (Exception ex) {
              Notifications.Bus.notify(new Notification(groupId,
                psiFile.getName() + " formatting with Emacs failed", ExceptionUtil.getUserStackTrace(ex, LOG),
                NotificationType.ERROR), project);
              LOG.error(ex);
            }
          }, project.getDisposed());
        }
      });
      handler.startNotify();
    } catch (Exception ex) {
      Notifications.Bus.notify(new Notification(groupId,
        psiFile.getName() + " formatting with Emacs failed", ExceptionUtil.getUserStackTrace(ex, LOG),
        NotificationType.ERROR), project);
      LOG.error(ex);
    }
  }
}
