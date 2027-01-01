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

package org.intellij.erlang.rebar.settings;

import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.application.impl.ApplicationImpl;
import com.intellij.testFramework.PlatformTestUtil;
import org.intellij.erlang.sdk.ErlangSdkForSmallIdes;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.sdk.ErlangSystemUtil;
import org.intellij.erlang.settings.ErlangExternalToolsConfigurable;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

public class ErlangExternalToolsConfigurableSmallIdeTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  public ErlangExternalToolsConfigurableSmallIdeTest() {
    super(true);
  }

  // #2122: the Settings dialog asks isModified() when its window gets the focus back, where the platform prohibits locks
  public void testIsModifiedWhereLocksAreProhibited() {
    assertTrue(ErlangSystemUtil.isSmallIde());
    ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), "testData/mockSdk-R15B02/");
    try {
      ErlangExternalToolsConfigurable configurable = new ErlangExternalToolsConfigurable(getProject());
      ApplicationImpl application = (ApplicationImpl) ApplicationManager.getApplication();
      Boolean modified = application.getThreadingSupport().withLocksProhibited("#2122", configurable::isModified);
      assertFalse(modified);
    }
    finally {
      ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), "");
    }
  }

  // the same focus handler calls reset() when the page turned modified while the window was inactive
  public void testResetAfterLibraryChangeWhereLocksAreProhibited() {
    ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), "testData/mockSdk-R15B02/");
    try {
      ErlangExternalToolsConfigurable configurable = new ErlangExternalToolsConfigurable(getProject());
      ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), "testData/mockSdk-R16B/");
      ApplicationImpl application = (ApplicationImpl) ApplicationManager.getApplication();
      assertTrue(application.getThreadingSupport().withLocksProhibited("#2122", configurable::isModified));
      application.getThreadingSupport().withLocksProhibited("#2122", () -> {
        configurable.reset();
        return null;
      });
      assertFalse(application.getThreadingSupport().withLocksProhibited("#2122", configurable::isModified));
    }
    finally {
      ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), "");
    }
  }

  public void testSdkPathOnPooledThread() throws Exception {
    ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), "testData/mockSdk-R15B02/");
    try {
      // waitForFuture, not get(): it dispatches the events of the UI thread while it waits, which lets go of the
      // write-intent lock the test holds there. With get(), a write action that 2026.3 starts from a background thread
      // waits for that lock, the read action of the task waits behind the write action, and the test hangs.
      String path = PlatformTestUtil.waitForFuture(
        ApplicationManager.getApplication().executeOnPooledThread(() -> ErlangSdkType.getSdkPath(getProject())));
      assertEquals("testData/mockSdk-R15B02/", path);
    }
    finally {
      ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), "");
    }
  }
}
