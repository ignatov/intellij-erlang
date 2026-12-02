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

package org.intellij.erlang.rebar.importWizard;

import com.intellij.openapi.util.SystemInfo;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.vfs.LocalFileSystem;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.testFramework.fixtures.BasePlatformTestCase;

import java.io.File;
import java.io.IOException;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;

public class RebarProjectRootStepTest extends BasePlatformTestCase {
  // The sh script that `rebar3 local install` writes is not an escript; "Fetch dependencies with rebar" must run it directly.
  public void testFetchDependenciesRunsShellScriptDirectly() throws Exception {
    if (SystemInfo.isWindows) return;
    File project = createProject();
    File rebar3 = createExecutable(FileUtil.createTempDirectory("rebar_bin", null), "rebar3",
                                   "#!/usr/bin/env sh\n## Rebar3 3.28.0\necho \"$@\" > fetched.txt\n");
    fetchDependencies(project, rebar3);
    assertFetched(project);
  }

  // The escript form of rebar3 is run with escript, as before.
  public void testFetchDependenciesRunsEscriptWithEscript() throws Exception {
    if (SystemInfo.isWindows) return;
    File project = createProject();
    File rebar3 = createExecutable(FileUtil.createTempDirectory("rebar_bin", null), "rebar3",
                                   "#!/usr/bin/env escript\n%% Rebar3 3.28.0\n" +
                                   "main(Args) -> ok = file:write_file(\"fetched.txt\", [lists:join(\" \", Args), \"\\n\"]).\n");
    fetchDependencies(project, rebar3);
    assertFetched(project);
  }

  private static File createProject() throws IOException {
    File project = FileUtil.createTempDirectory("rebar_project", null);
    FileUtil.writeToFile(new File(project, "rebar.config"), "{deps, []}.\n");
    return project;
  }

  private static void assertFetched(File project) throws IOException {
    File fetched = new File(project, "fetched.txt");
    assertTrue("rebar was not run with get-deps in " + project, fetched.isFile());
    assertEquals("get-deps", FileUtil.loadFile(fetched, StandardCharsets.UTF_8).trim());
  }

  private static void fetchDependencies(File project, File rebar) throws Exception {
    VirtualFile root = LocalFileSystem.getInstance().refreshAndFindFileByIoFile(project);
    assertNotNull(root);
    Method method = RebarProjectRootStep.class.getDeclaredMethod("fetchDependencies", VirtualFile.class, String.class);
    method.setAccessible(true);
    method.invoke(null, root, rebar.getPath());
  }

  private static File createExecutable(File directory, String name, String text) throws IOException {
    File file = new File(directory, name);
    Files.writeString(file.toPath(), text);
    assertTrue(file.setExecutable(true));
    return file;
  }
}
