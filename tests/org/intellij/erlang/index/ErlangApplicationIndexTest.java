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

package org.intellij.erlang.index;

import com.intellij.openapi.Disposable;
import com.intellij.openapi.application.WriteAction;
import com.intellij.openapi.extensions.ExtensionPointName;
import com.intellij.openapi.roots.CompilerModuleExtension;
import com.intellij.openapi.roots.ModuleRootManager;
import com.intellij.openapi.roots.ModuleRootManagerEx;
import com.intellij.openapi.roots.ModuleRootModificationUtil;
import com.intellij.openapi.util.Disposer;
import com.intellij.openapi.vfs.DeprecatedVirtualFileSystem;
import com.intellij.openapi.vfs.VfsUtil;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.openapi.vfs.VirtualFileSystem;
import com.intellij.psi.search.GlobalSearchScope;
import com.intellij.testFramework.ExtensionTestUtil;
import com.intellij.testFramework.LightVirtualFile;
import com.intellij.util.KeyedLazyInstance;
import com.intellij.util.ThrowableRunnable;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.io.IOException;
import java.util.List;

public class ErlangApplicationIndexTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  /**
   * The factories of module extensions; without them a module has no {@link CompilerModuleExtension},
   * as in the IDEs without the Java plugin.
   */
  private static final ExtensionPointName<Object> MODULE_EXTENSION_BRIDGE_FACTORY_EP =
    ExtensionPointName.create("com.intellij.workspaceModel.moduleExtensionBridgeFactory");

  public void testHighestVersionWins() {
    doTest("foo-1.10", "foo-1.9", "foo-1.10");
  }

  public void testHighestVersionWinsWhenLastComponentGainsDigit() {
    doTest("foo-10.2.7.10", "foo-10.2.7.9", "foo-10.2.7.10");
  }

  public void testHighestVersionWinsWithSameNumberOfDigits() {
    doTest("foo-1.2.4", "foo-1.2.3", "foo-1.2.4");
  }

  public void testLongerVersionWins() {
    doTest("foo-8.5.4.1", "foo-8.5.4", "foo-8.5.4.1");
  }

  public void testTrailingZeroComponentWins() {
    doTest("foo-1.0.0", "foo-1.0", "foo-1.0.0");
  }

  public void testTrailingZeroComponentWinsInReverseOrder() {
    doTest("foo-1.0.0", "foo-1.0.0", "foo-1.0");
  }

  public void testTrailingZeroComponentsWin() {
    doTest("foo-1.2.0.0", "foo-1.2", "foo-1.2.0.0");
  }

  public void testTrailingZeroComponentWinsOverMajorOnly() {
    doTest("foo-1.0", "foo-1", "foo-1.0");
  }

  public void testNoVersionWins() {
    doTest("foo", "foo-1.9", "foo-1.10", "foo");
  }

  public void testSamePathLengthSmallerPathWins() {
    doTestWithPaths("a/foo-1.0", "b/foo-1.0", "a/foo-1.0");
  }

  public void testSamePathLengthSmallerPathWinsInReverseOrder() {
    doTestWithPaths("a/foo-1.0", "a/foo-1.0", "b/foo-1.0");
  }

  public void testShorterPathWins() {
    doTestWithPaths("lib/foo-1.0", "longer/foo-1.0", "lib/foo-1.0");
  }

  public void testModuleWithoutCompilerModuleExtension() {
    myFixture.addFileToProject("lib/foo/ebin/foo.app", "{application, foo, []}.");
    Disposable withoutExtensions = Disposer.newDisposable();
    try {
      ExtensionTestUtil.maskExtensions(MODULE_EXTENSION_BRIDGE_FACTORY_EP, List.of(), withoutExtensions);
      ModuleRootManagerEx.getInstanceEx(getModule()).dropCaches();
      assertNull(ModuleRootManager.getInstance(getModule()).getModuleExtension(CompilerModuleExtension.class));
      VirtualFile appDir = ErlangApplicationIndex.getApplicationDirectoryByName("foo", GlobalSearchScope.allScope(getProject()));
      assertEquals(myFixture.findFileInTempDir("lib/foo"), appDir);
    }
    finally {
      Disposer.dispose(withoutExtensions);
      ModuleRootManagerEx.getInstanceEx(getModule()).dropCaches();
    }
  }

  public void testScopeWithoutProject() {
    myFixture.addFileToProject("lib/foo/ebin/foo.app", "{application, foo, []}.");
    assertNotNull(ErlangApplicationIndex.getApplicationDirectoryByName("foo", GlobalSearchScope.allScope(getProject())));
    assertNull(ErlangApplicationIndex.getApplicationDirectoryByName("foo", GlobalSearchScope.EMPTY_SCOPE));
  }

  public void testAppFileInModuleEbinOutputDirectory() throws Exception {
    doWithOutputDirectory("lib/bar-1.0/ebin", ebin -> {
      createFile(ebin, "bar.app");
      VirtualFile appDir = ErlangApplicationIndex.getApplicationDirectoryByName("bar", GlobalSearchScope.allScope(getProject()));
      assertEquals(ebin.getParent(), appDir);
      assertNull(ErlangApplicationIndex.getApplicationDirectoryByName("baz", GlobalSearchScope.allScope(getProject())));
    });
  }

  public void testAppDirectoryInModuleEbinOutputDirectoryIsIgnored() throws Exception {
    doWithOutputDirectory("lib/bar-1.0/ebin", ebin -> {
      WriteAction.runAndWait(() -> ebin.createChildDirectory(this, "bar.app"));
      assertNull(ErlangApplicationIndex.getApplicationDirectoryByName("bar", GlobalSearchScope.allScope(getProject())));
    });
  }

  public void testModuleOutputDirectoryNotNamedEbinIsIgnored() throws Exception {
    doWithOutputDirectory("lib/bar-1.0/out", out -> {
      createFile(out, "bar.app");
      assertNull(ErlangApplicationIndex.getApplicationDirectoryByName("bar", GlobalSearchScope.allScope(getProject())));
    });
  }

  public void testModuleEbinOutputDirectoryWinsOverIndexedVersionedDirectory() throws Exception {
    myFixture.addFileToProject("lib/foo-1.0/ebin/foo.app", "{application, foo, []}.");
    doWithOutputDirectory("lib/foo/ebin", ebin -> {
      createFile(ebin, "foo.app");
      List<VirtualFile> dirs = ErlangApplicationIndex.getAllApplicationDirectories(getProject(), GlobalSearchScope.allScope(getProject()));
      assertContainsElements(dirs, ebin.getParent());
      assertDoesntContain(dirs, myFixture.findFileInTempDir("lib/foo-1.0"));
    });
  }

  public void testAppFileOfOtherApplicationInModuleEbinOutputDirectoryIsIgnored() throws Exception {
    myFixture.addFileToProject("lib/bar-1.0/ebin/bar.app", "{application, bar, []}.");
    doWithOutputDirectory("lib/foo/ebin", ebin -> {
      createFile(ebin, "foo.app");
      List<VirtualFile> dirs = ErlangApplicationIndex.getAllApplicationDirectories(getProject(), GlobalSearchScope.allScope(getProject()));
      assertContainsElements(dirs, myFixture.findFileInTempDir("lib/bar-1.0"));
    });
  }

  public void testAllApplicationDirectoriesHaveAppOnlyInModuleEbinOutputDirectory() throws Exception {
    doWithOutputDirectory("lib/onlyebin/ebin", ebin -> {
      createFile(ebin, "onlyebin.app");
      GlobalSearchScope scope = GlobalSearchScope.allScope(getProject());
      assertEquals(ebin.getParent(), ErlangApplicationIndex.getApplicationDirectoryByName("onlyebin", scope));
      assertContainsElements(ErlangApplicationIndex.getAllApplicationDirectories(getProject(), scope), ebin.getParent());
    });
  }

  public void testAllApplicationDirectoriesDeduplicatesAppFilesInModuleEbinOutputDirectory() throws Exception {
    doWithOutputDirectory("lib/onlyebin_dup/ebin", ebin -> {
      createFile(ebin, "onlyebin_dup.app");
      createFile(ebin, "onlyebin_dup.app.src");
      List<VirtualFile> dirs = ErlangApplicationIndex.getAllApplicationDirectories(getProject(), GlobalSearchScope.allScope(getProject()));
      assertEquals(1, dirs.stream().filter(ebin.getParent()::equals).count());
    });
  }

  public void testAllApplicationDirectoriesIgnoresNonApplicationFilesInModuleEbinOutputDirectory() throws Exception {
    doWithOutputDirectory("lib/onlyebin_nonapp/ebin", ebin -> {
      createFile(ebin, "onlyebin_nonapp.beam");
      WriteAction.runAndWait(() -> ebin.createChildDirectory(this, "onlyebin_nonapp.app"));
      List<VirtualFile> dirs = ErlangApplicationIndex.getAllApplicationDirectories(getProject(), GlobalSearchScope.allScope(getProject()));
      assertDoesntContain(dirs, ebin.getParent());
    });
  }

  public void testAllApplicationDirectoriesAndLookupAgreeOnAppSrcInModuleEbinOutputDirectory() throws Exception {
    doWithOutputDirectory("lib/onlyebin_appsrc/ebin", ebin -> {
      createFile(ebin, "onlyebin_appsrc.app.src");
      GlobalSearchScope scope = GlobalSearchScope.allScope(getProject());
      assertContainsElements(ErlangApplicationIndex.getAllApplicationDirectories(getProject(), scope), ebin.getParent());
      assertEquals(ebin.getParent(), ErlangApplicationIndex.getApplicationDirectoryByName("onlyebin_appsrc", scope));
    });
  }

  public void testLookupByNameInCaseInsensitiveModuleEbinOutputDirectoryMatchesCaseExactly() {
    String protocol = "erlang-cifs-test";
    String ebinPath = "/lib/onlyebin_case/ebin";
    VirtualFile[] ebinHolder = new VirtualFile[1];
    VirtualFileSystem caseInsensitiveFs = new DeprecatedVirtualFileSystem() {
      @Override
      public @NotNull String getProtocol() {
        return protocol;
      }

      @Override
      public boolean isCaseSensitive() {
        return false;
      }

      @Override
      public @Nullable VirtualFile findFileByPath(@NotNull String path) {
        return ebinPath.equals(path) ? ebinHolder[0] : null;
      }

      @Override
      public void refresh(boolean asynchronous) {
      }

      @Override
      public @Nullable VirtualFile refreshAndFindFileByPath(@NotNull String path) {
        return findFileByPath(path);
      }
    };
    LightVirtualFile appDir = new LightVirtualFile("onlyebin_case") {
      @Override
      public boolean isDirectory() {
        return true;
      }

      @Override
      public @NotNull VirtualFileSystem getFileSystem() {
        return caseInsensitiveFs;
      }
    };
    LightVirtualFile[] appFileHolder = new LightVirtualFile[1];
    LightVirtualFile ebinDir = new LightVirtualFile("ebin") {
      @Override
      public boolean isDirectory() {
        return true;
      }

      @Override
      public VirtualFile getParent() {
        return appDir;
      }

      @Override
      public VirtualFile[] getChildren() {
        return new VirtualFile[]{appFileHolder[0]};
      }

      @Override
      public @Nullable VirtualFile findChild(@NotNull String name) {
        return appFileHolder[0].getName().equalsIgnoreCase(name) ? appFileHolder[0] : null;
      }

      @Override
      public @NotNull VirtualFileSystem getFileSystem() {
        return caseInsensitiveFs;
      }

      @Override
      public @NotNull String getPath() {
        return ebinPath;
      }
    };
    appFileHolder[0] = new LightVirtualFile("onlyebin_case.app") {
      @Override
      public VirtualFile getParent() {
        return ebinDir;
      }

      @Override
      public @NotNull VirtualFileSystem getFileSystem() {
        return caseInsensitiveFs;
      }
    };
    ebinHolder[0] = ebinDir;

    Disposable disposable = Disposer.newDisposable();
    CompilerModuleExtension extension = CompilerModuleExtension.getInstance(getModule());
    assertNotNull(extension);
    boolean inherited = extension.isCompilerOutputPathInherited();
    String outputUrl = extension.getCompilerOutputUrl();
    try {
      ExtensionTestUtil.addExtensions(VirtualFileSystem.EP_NAME, List.of(new KeyedLazyInstance<>() {
        @Override
        public @NotNull String getKey() {
          return protocol;
        }

        @Override
        public @NotNull VirtualFileSystem getInstance() {
          return caseInsensitiveFs;
        }
      }), disposable);
      setCompilerOutputPath(protocol + "://" + ebinPath);
      assertNotNull(ebinDir.findChild("Onlyebin_case.app"));
      GlobalSearchScope scope = GlobalSearchScope.allScope(getProject());
      assertEquals(appDir, ErlangApplicationIndex.getApplicationDirectoryByName("onlyebin_case", scope));
      assertNull(ErlangApplicationIndex.getApplicationDirectoryByName("Onlyebin_case", scope));
    }
    finally {
      ModuleRootModificationUtil.updateModel(getModule(), model -> {
        CompilerModuleExtension modelExtension = model.getModuleExtension(CompilerModuleExtension.class);
        modelExtension.setCompilerOutputPath(outputUrl);
        modelExtension.inheritCompilerOutputPath(inherited);
      });
      Disposer.dispose(disposable);
    }
  }

  public void testApplicationDirectoriesContainingIndexedFile() {
    myFixture.addFileToProject("lib/foo/ebin/foo.app", "{application, foo, []}.");
    myFixture.addFileToProject("_build/default/lib/foo/ebin/foo.app", "{application, foo, []}.");
    VirtualFile file = myFixture.addFileToProject("lib/foo/src/foo.erl", "-module(foo).").getVirtualFile();
    VirtualFile other = myFixture.addFileToProject("other/bar.erl", "-module(bar).").getVirtualFile();

    GlobalSearchScope scope = GlobalSearchScope.allScope(getProject());
    assertEquals(List.of(myFixture.findFileInTempDir("lib/foo")),
                 ErlangApplicationIndex.getApplicationDirectoriesContaining(getProject(), file, scope));
    assertEmpty(ErlangApplicationIndex.getApplicationDirectoriesContaining(getProject(), other, scope));
  }

  public void testApplicationDirectoriesContainingFileOfModuleEbinOutputDirectory() throws Exception {
    doWithOutputDirectory("lib/bar-1.0/ebin", ebin -> {
      createFile(ebin, "bar.app");
      VirtualFile libDir = ebin.getParent();
      VirtualFile file = WriteAction.computeAndWait(() -> VfsUtil.createDirectoryIfMissing(libDir, "src").createChildData(this, "bar.erl"));

      GlobalSearchScope scope = GlobalSearchScope.allScope(getProject());
      assertEquals(List.of(libDir), ErlangApplicationIndex.getApplicationDirectoriesContaining(getProject(), file, scope));
      assertEmpty(ErlangApplicationIndex.getApplicationDirectoriesContaining(getProject(), libDir, scope));
    });
  }

  public void testNonApplicationFilesInModuleEbinOutputDirectoryAreIgnored() throws Exception {
    doWithOutputDirectory("lib/bar-1.0/ebin", ebin -> {
      createFile(ebin, "bar.beam");
      WriteAction.runAndWait(() -> ebin.createChildDirectory(this, "sub.app"));
      VirtualFile libDir = ebin.getParent();
      VirtualFile file = WriteAction.computeAndWait(() -> VfsUtil.createDirectoryIfMissing(libDir, "src").createChildData(this, "bar.erl"));

      assertEmpty(ErlangApplicationIndex.getApplicationDirectoriesContaining(getProject(), file, GlobalSearchScope.allScope(getProject())));
    });
  }

  private void doTestWithPaths(String expectedPath, String... paths) {
    for (String path : paths) {
      myFixture.addFileToProject(path + "/ebin/foo.app", "{application, foo, []}.");
    }
    VirtualFile appDir = ErlangApplicationIndex.getApplicationDirectoryByName("foo", GlobalSearchScope.allScope(getProject()));
    assertEquals(myFixture.findFileInTempDir(expectedPath), appDir);
  }

  /**
   * Creates the directory outside the content roots of the project, so the index does not see it,
   * and makes it the compiler output directory of the module.
   */
  private void doWithOutputDirectory(String relativePath, ThrowableConsumer<VirtualFile> test) throws Exception {
    VirtualFile tempRoot = myFixture.getTempDirFixture().getFile("").getParent();
    String rootName = "out" + getTestName(false);
    VirtualFile outputDir = WriteAction.computeAndWait(() -> VfsUtil.createDirectoryIfMissing(tempRoot, rootName + "/" + relativePath));
    CompilerModuleExtension extension = CompilerModuleExtension.getInstance(getModule());
    assertNotNull(extension);
    boolean inherited = extension.isCompilerOutputPathInherited();
    String outputUrl = extension.getCompilerOutputUrl();
    try {
      setCompilerOutputPath(outputDir.getUrl());
      test.consume(outputDir);
    }
    finally {
      ModuleRootModificationUtil.updateModel(getModule(), model -> {
        CompilerModuleExtension modelExtension = model.getModuleExtension(CompilerModuleExtension.class);
        modelExtension.setCompilerOutputPath(outputUrl);
        modelExtension.inheritCompilerOutputPath(inherited);
      });
      WriteAction.runAndWait((ThrowableRunnable<IOException>)() -> {
        VirtualFile root = tempRoot.findChild(rootName);
        if (root != null) root.delete(this);
      });
    }
  }

  private void setCompilerOutputPath(String url) {
    ModuleRootModificationUtil.updateModel(getModule(), model -> {
      CompilerModuleExtension modelExtension = model.getModuleExtension(CompilerModuleExtension.class);
      modelExtension.inheritCompilerOutputPath(false);
      modelExtension.setCompilerOutputPath(url);
    });
    assertEquals(url, ModuleRootManager.getInstance(getModule()).getModuleExtension(CompilerModuleExtension.class).getCompilerOutputUrl());
  }

  private VirtualFile createFile(VirtualFile dir, String name) throws IOException {
    return WriteAction.computeAndWait(() -> dir.createChildData(this, name));
  }

  private interface ThrowableConsumer<T> {
    void consume(T t) throws Exception;
  }

  private void doTest(String expectedDirName, String... dirNames) {
    for (String dirName : dirNames) {
      myFixture.addFileToProject("lib/" + dirName + "/ebin/foo.app", "{application, foo, []}.");
    }
    VirtualFile appDir = ErlangApplicationIndex.getApplicationDirectoryByName("foo", GlobalSearchScope.allScope(getProject()));
    assertNotNull(appDir);
    assertEquals(expectedDirName, appDir.getName());
  }
}
