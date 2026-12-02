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

package org.intellij.erlang.actions;

import com.intellij.codeInsight.actions.onSave.FormatOnSaveOptions;
import com.intellij.notification.Notification;
import com.intellij.notification.NotificationType;
import com.intellij.notification.Notifications;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.util.SystemInfo;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.PlatformTestUtil;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import com.intellij.util.FileContentUtilCore;
import org.intellij.erlang.emacs.EmacsSettings;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;

public class ErlangEmacsFormatActionTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return new DefaultLightProjectDescriptor() {
      @Override
      public Sdk getSdk() {
        return ErlangSdkType.createMockSdk("testData/mockSdk-R15B02/", ErlangSdkRelease.V_R15B02);
      }
    };
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    setUpProjectSdk();
  }

  @Override
  protected void tearDown() throws Exception {
    try {
      EmacsSettings.getInstance(getProject()).setEmacsPath("");
    }
    catch (Throwable e) {
      addSuppressedException(e);
    }
    finally {
      super.tearDown();
    }
  }

  // #1901: text typed while Emacs runs must not be replaced by the output Emacs made from the saved file.
  public void testEditsMadeWhileEmacsRunsAreKept() throws Exception {
    if (SystemInfo.isWindows) return;
    Notification notification = runFakeEmacs(null, () -> myFixture.type("%% typed\n"));
    String text = myFixture.getEditor().getDocument().getText();
    assertTrue("the text typed while Emacs ran is lost:\n" + text, text.contains("%% typed"));
    assertEquals(NotificationType.WARNING, notification.getType());
    assertEquals("a.erl was changed while Emacs was running; the Emacs result was not applied", notification.getContent());
  }

  public void testUnchangedFileIsFormatted() throws Exception {
    if (SystemInfo.isWindows) return;
    Notification notification = runFakeEmacs(null, null);
    assertEquals(FORMATTED, myFixture.getEditor().getDocument().getText());
    assertEquals(NotificationType.INFORMATION, notification.getType());
    assertEquals("a.erl formatted with Emacs", notification.getContent());
  }

  public void testUnsavedFileIsFormattedWhenReformatOnSaveIsEnabled() throws Exception {
    if (SystemInfo.isWindows) return;
    FormatOnSaveOptions options = FormatOnSaveOptions.getInstance(getProject());
    boolean enabled = options.isRunOnSaveEnabled();
    options.setRunOnSaveEnabled(true);
    try {
      Notification notification = runFakeEmacs(() -> myFixture.type("g()->ok.\n"), null);
      assertEquals(FORMATTED, myFixture.getEditor().getDocument().getText());
      assertEquals(NotificationType.INFORMATION, notification.getType());
      assertEquals("a.erl formatted with Emacs", notification.getContent());
    }
    finally {
      options.setRunOnSaveEnabled(enabled);
    }
  }

  public void testFileReparsedWhileEmacsRunsIsFormatted() throws Exception {
    if (SystemInfo.isWindows) return;
    Notification notification = runFakeEmacs(null, () -> FileContentUtilCore.reparseFiles(myFixture.getFile().getVirtualFile()));
    assertEquals(FORMATTED, myFixture.getEditor().getDocument().getText());
    assertEquals(NotificationType.INFORMATION, notification.getType());
    assertEquals("a.erl formatted with Emacs", notification.getContent());
  }

  // Emacs visits the edited file, so that the project's .dir-locals.el applies, and reads the editor text from a copy.
  public void testEmacsVisitsTheEditedFileAndReadsTheEditorText() throws Exception {
    if (SystemInfo.isWindows) return;
    runFakeEmacs(() -> myFixture.type("g() -> ok.\n"), null);
    String path = myFixture.getFile().getVirtualFile().getCanonicalPath();
    assertTrue(myEmacsCommand, myEmacsCommand.contains("(find-file \"" + path + "\")"));
    assertEquals("-module(a).\nf() ->\nok.\ng() -> ok.\n", myEmacsInput);
  }

  private String myEmacsCommand;
  private String myEmacsInput;

  private static final String FORMATTED = "-module(a).\nf() ->\n    ok.\n";

  private @NotNull Notification runFakeEmacs(@Nullable Runnable beforeAction, @Nullable Runnable whileRunning) throws Exception {
    File directory = FileUtil.createTempDirectory("fakeEmacs", null, true);
    try {
      File marker = new File(directory, "go");
      File emacs = new File(directory, "emacs");
      Files.writeString(emacs.toPath(),
                        "#!/bin/sh\n" +
                        "while [ ! -e '" + marker.getPath() + "' ]; do sleep 0.05; done\n" +
                        "out=$(printf '%s' \"$3\" | sed -n 's/.*(write-region (point-min) (point-max) \"\\([^\"]*\\)\").*/\\1/p')\n" +
                        "printf '%s' \"$3\" > '" + new File(directory, "command").getPath() + "'\n" +
                        "in=$(printf '%s' \"$3\" | sed -n 's/.*(insert-file-contents \"\\([^\"]*\\)\").*/\\1/p')\n" +
                        "if [ -n \"$in\" ]; then cp \"$in\" '" + new File(directory, "input").getPath() + "'; fi\n" +
                        "printf -- '-module(a).\\nf() ->\\n    ok.\\n' > \"$out\"\n",
                        StandardCharsets.UTF_8);
      assertTrue(emacs.setExecutable(true));
      EmacsSettings.getInstance(getProject()).setEmacsPath(emacs.getPath());

      List<Notification> notifications = new CopyOnWriteArrayList<>();
      getProject().getMessageBus().connect(getTestRootDisposable()).subscribe(Notifications.TOPIC, new Notifications() {
        @Override
        public void notify(@NotNull Notification notification) {
          notifications.add(notification);
        }
      });

      myFixture.configureByText("a.erl", "-module(a).\nf() ->\nok.\n<caret>");
      if (beforeAction != null) beforeAction.run();
      myFixture.testAction(new ErlangEmacsFormatAction());
      String launchText = myFixture.getEditor().getDocument().getText();
      long onSaveDeadline = System.currentTimeMillis() + 3000;
      while (launchText.equals(myFixture.getEditor().getDocument().getText()) && System.currentTimeMillis() < onSaveDeadline) {
        PlatformTestUtil.dispatchAllEventsInIdeEventQueue();
        PlatformTestUtil.waitForAlarm(10);
      }
      assertEmpty("the action did not start Emacs: " + notifications, notifications);

      if (whileRunning != null) whileRunning.run();
      assertTrue(marker.createNewFile());

      long deadline = System.currentTimeMillis() + 20000;
      while (notifications.isEmpty() && System.currentTimeMillis() < deadline) {
        PlatformTestUtil.dispatchAllEventsInIdeEventQueue();
        PlatformTestUtil.waitForAlarm(10);
      }
      assertSize(1, notifications);
      myEmacsCommand = FileUtil.loadFile(new File(directory, "command"), StandardCharsets.UTF_8);
      File input = new File(directory, "input");
      myEmacsInput = input.exists() ? FileUtil.loadFile(input, StandardCharsets.UTF_8) : null;
      return notifications.get(0);
    }
    finally {
      FileUtil.delete(directory);
    }
  }
}
