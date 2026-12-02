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

import com.intellij.execution.configurations.GeneralCommandLine;
import com.intellij.openapi.ui.Messages;
import com.intellij.openapi.ui.TestDialog;
import com.intellij.openapi.ui.TestDialogManager;
import com.intellij.openapi.util.SystemInfo;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.vfs.LocalFileSystem;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.testFramework.fixtures.BasePlatformTestCase;
import org.intellij.erlang.jps.model.JpsErlangSdkType;

import java.io.File;
import java.io.IOException;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.List;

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

  public void testFetchDependenciesCommandLineOfShellScript() throws Exception {
    File rebar3 = createExecutable(FileUtil.createTempDirectory("rebar_bin", null), "rebar3",
                                   "#!/usr/bin/env sh\n## Rebar3 3.28.0\nexec erl \"$@\"\n");
    String sdkPath = new File("testData/mockSdk-R15B02").getAbsolutePath();
    GeneralCommandLine commandLine = RebarProjectRootStep.getFetchDependenciesCommandLine("/project", rebar3.getPath(), sdkPath);
    assertEquals(rebar3.getPath(), commandLine.getExePath());
    assertEquals(List.of("get-deps"), commandLine.getParametersList().getList());
    String sdkBin = JpsErlangSdkType.getByteCodeInterpreterExecutable(sdkPath).getParent();
    assertTrue(commandLine.getEnvironment().get("PATH").startsWith(sdkBin + File.pathSeparator));
  }

  public void testFetchDependenciesCommandLineOfEscript() throws Exception {
    File rebar3 = createExecutable(FileUtil.createTempDirectory("rebar_bin", null), "rebar3",
                                   "#!/usr/bin/env escript\n%% Rebar3 3.28.0\n");
    String sdkPath = new File("testData/mockSdk-R15B02").getAbsolutePath();
    GeneralCommandLine commandLine = RebarProjectRootStep.getFetchDependenciesCommandLine("/project", rebar3.getPath(), sdkPath);
    assertEquals(JpsErlangSdkType.getScriptInterpreterExecutable(sdkPath).getAbsolutePath(), commandLine.getExePath());
    assertEquals(List.of(rebar3.getPath(), "get-deps"), commandLine.getParametersList().getList());
    assertNull(commandLine.getEnvironment().get("PATH"));
  }

  // A fetch that fails is reported, and the import goes on.
  public void testFailedFetchIsReported() throws Exception {
    if (SystemInfo.isWindows) return;
    File project = createProject();
    File rebar3 = createExecutable(FileUtil.createTempDirectory("rebar_bin", null), "rebar3",
                                   "#!/usr/bin/env sh\necho 'no network'\nexit 3\n");
    List<String> messages = fetchDependenciesCollectingMessages(project, rebar3);
    assertEquals(1, messages.size());
    assertTrue(messages.get(0), messages.get(0).contains("exited with code 3"));
    assertTrue(messages.get(0), messages.get(0).contains("no network"));
  }

  // A rebar that cannot be started is reported, and the import goes on.
  public void testRebarThatCannotStartIsReported() throws Exception {
    if (SystemInfo.isWindows) return;
    File project = createProject();
    File rebar3 = new File(FileUtil.createTempDirectory("rebar_bin", null), "rebar3");
    Files.writeString(rebar3.toPath(), "#!/usr/bin/env sh\necho \"$@\" > fetched.txt\n");
    assertTrue(rebar3.setExecutable(false));
    List<String> messages = fetchDependenciesCollectingMessages(project, rebar3);
    assertEquals(1, messages.size());
    assertTrue(messages.get(0), messages.get(0).contains("Cannot run program"));
  }

  private static List<String> fetchDependenciesCollectingMessages(File project, File rebar) throws Exception {
    List<String> messages = new ArrayList<>();
    TestDialog previous = TestDialogManager.setTestDialog(message -> {
      messages.add(message);
      return Messages.OK;
    });
    try {
      fetchDependencies(project, rebar);
    }
    finally {
      TestDialogManager.setTestDialog(previous);
    }
    return messages;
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
