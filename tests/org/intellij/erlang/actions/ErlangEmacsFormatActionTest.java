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

import com.intellij.notification.Notification;
import com.intellij.notification.NotificationType;
import com.intellij.notification.Notifications;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.util.SystemInfo;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.PlatformTestUtil;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import org.intellij.erlang.emacs.EmacsSettings;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;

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
    Notification notification = runFakeEmacs(true);
    String text = myFixture.getEditor().getDocument().getText();
    assertTrue("the text typed while Emacs ran is lost:\n" + text, text.contains("%% typed"));
    assertEquals(NotificationType.WARNING, notification.getType());
    assertEquals("a.erl was changed while Emacs was running; the Emacs result was not applied", notification.getContent());
  }

  public void testUnchangedFileIsFormatted() throws Exception {
    if (SystemInfo.isWindows) return;
    Notification notification = runFakeEmacs(false);
    assertEquals(FORMATTED, myFixture.getEditor().getDocument().getText());
    assertEquals(NotificationType.INFORMATION, notification.getType());
    assertEquals("a.erl formatted with Emacs", notification.getContent());
  }

  private static final String FORMATTED = "-module(a).\nf() ->\n    ok.\n";

  private @NotNull Notification runFakeEmacs(boolean typeWhileRunning) throws Exception {
    File directory = FileUtil.createTempDirectory("fakeEmacs", null, true);
    try {
      File marker = new File(directory, "go");
      File emacs = new File(directory, "emacs");
      Files.writeString(emacs.toPath(),
                        "#!/bin/sh\n" +
                        "while [ ! -e '" + marker.getPath() + "' ]; do sleep 0.05; done\n" +
                        "out=$(printf '%s' \"$3\" | sed -n 's/.*(write-region (point-min) (point-max) \"\\([^\"]*\\)\").*/\\1/p')\n" +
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
      myFixture.testAction(new ErlangEmacsFormatAction());
      assertEmpty("the action did not start Emacs: " + notifications, notifications);

      if (typeWhileRunning) myFixture.type("%% typed\n");
      assertTrue(marker.createNewFile());

      long deadline = System.currentTimeMillis() + 20000;
      while (notifications.isEmpty() && System.currentTimeMillis() < deadline) {
        PlatformTestUtil.dispatchAllEventsInIdeEventQueue();
        PlatformTestUtil.waitForAlarm(10);
      }
      assertSize(1, notifications);
      return notifications.get(0);
    }
    finally {
      FileUtil.delete(directory);
    }
  }
}
