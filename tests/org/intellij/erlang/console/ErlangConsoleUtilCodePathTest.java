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

package org.intellij.erlang.console;

import com.intellij.openapi.Disposable;
import com.intellij.openapi.extensions.ExtensionPointName;
import com.intellij.openapi.roots.CompilerModuleExtension;
import com.intellij.openapi.roots.ModuleRootManager;
import com.intellij.openapi.roots.ModuleRootManagerEx;
import com.intellij.openapi.util.Disposer;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.testFramework.ExtensionTestUtil;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.ArrayList;
import java.util.List;

public class ErlangConsoleUtilCodePathTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  /**
   * The only factory of {@link CompilerModuleExtension} belongs to the Java plugin. PyCharm, WebStorm and the other IDEs
   * without it give no such extension, which the test stands for by hiding the factories of module extensions.
   */
  private static final ExtensionPointName<Object> MODULE_EXTENSION_BRIDGE_FACTORY_EP =
    ExtensionPointName.create("com.intellij.workspaceModel.moduleExtensionBridgeFactory");

  public void testCodePathWithoutCompilerModuleExtension() {
    Disposable withoutExtensions = Disposer.newDisposable();
    try {
      ExtensionTestUtil.maskExtensions(MODULE_EXTENSION_BRIDGE_FACTORY_EP, List.of(), withoutExtensions);
      ModuleRootManagerEx.getInstanceEx(getModule()).dropCaches();
      ModuleRootManager rootManager = ModuleRootManager.getInstance(getModule());
      assertNull(rootManager.getModuleExtension(CompilerModuleExtension.class));

      List<String> expected = new ArrayList<>();
      for (VirtualFile contentRoot : rootManager.getContentRoots()) {
        expected.add("-pa");
        expected.add(contentRoot.getPath());
      }
      assertEquals(expected, ErlangConsoleUtil.getCodePath(getModule(), false));
      assertEquals(expected, ErlangConsoleUtil.getCodePath(getModule(), true));
    }
    finally {
      Disposer.dispose(withoutExtensions);
      ModuleRootManagerEx.getInstanceEx(getModule()).dropCaches();
    }
  }
}
