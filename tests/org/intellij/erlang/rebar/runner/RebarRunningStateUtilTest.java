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

package org.intellij.erlang.rebar.runner;

import com.intellij.execution.ExecutionException;
import com.intellij.execution.configuration.EnvironmentVariablesData;
import com.intellij.execution.configurations.GeneralCommandLine;
import com.intellij.notification.Notification;
import com.intellij.notification.Notifications;
import com.intellij.openapi.actionSystem.AnAction;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import com.intellij.util.EnvironmentUtil;
import org.intellij.erlang.jps.model.JpsErlangSdkType;
import org.intellij.erlang.rebar.settings.RebarSettings;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangExternalToolsConfigureAction;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jdom.Element;

import java.io.File;
import java.io.IOException;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

public class RebarRunningStateUtilTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final List<String> WINDOWS_EXTENSIONS = List.of(".com", ".exe", ".bat", ".cmd");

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

  public void testCommandArgumentWithQuotedSpace() {
    assertRebarCommand("ct --dir \"/Users/John Smith/test\" --verbose", "ct", "--dir", "/Users/John Smith/test", "--verbose");
  }

  public void testCommandIsSplitOnSpaces() {
    assertRebarCommand("eunit  --module=sample_tests", "eunit", "--module=sample_tests");
  }

  public void testWorkingDirectoryUsesConfiguredPathWhenSet() {
    RebarEunitRunConfiguration configuration = new RebarEunitRunConfiguration(getProject(), "eunit");
    configuration.setModule(getModule());
    configuration.setWorkingDirectory("/custom/rebar/dir");
    assertEquals("/custom/rebar/dir", RebarRunningStateUtil.getWorkingDirectory(configuration));
    assertEquals(new File("/custom/rebar/dir"), RebarRunningStateUtil.getRebarCommandLine(configuration).getWorkDirectory());
  }

  public void testWriteAndReadExternalPreservesWorkingDirectory() throws Exception {
    RebarEunitRunConfiguration original = new RebarEunitRunConfiguration(getProject(), "eunit");
    original.setCommand("eunit --test=foo_tests:a_test");
    original.setWorkingDirectory("/repo/services/foo");
    Element element = new Element("configuration");
    original.writeExternal(element);

    RebarEunitRunConfiguration loaded = new RebarEunitRunConfiguration(getProject(), "eunit");
    loaded.readExternal(element);
    assertEquals("/repo/services/foo", loaded.getWorkingDirectory());

    RebarEunitRunConfiguration withTrailingSpace = new RebarEunitRunConfiguration(getProject(), "eunit");
    withTrailingSpace.setWorkingDirectory("/repo/services/foo ");
    assertEquals("/repo/services/foo ", withTrailingSpace.getWorkingDirectory());
    Element trailingSpaceElement = new Element("configuration");
    withTrailingSpace.writeExternal(trailingSpaceElement);
    RebarEunitRunConfiguration loadedTrailingSpace = new RebarEunitRunConfiguration(getProject(), "eunit");
    loadedTrailingSpace.readExternal(trailingSpaceElement);
    assertEquals("/repo/services/foo ", loadedTrailingSpace.getWorkingDirectory());

    RebarEunitRunConfiguration withoutWorkDir = new RebarEunitRunConfiguration(getProject(), "eunit");
    Element emptyElement = new Element("configuration");
    withoutWorkDir.writeExternal(emptyElement);
    RebarEunitRunConfiguration loadedEmpty = new RebarEunitRunConfiguration(getProject(), "eunit");
    loadedEmpty.setWorkingDirectory("/old/dir");
    loadedEmpty.readExternal(emptyElement);
    assertEquals("", loadedEmpty.getWorkingDirectory());
  }

  private void assertRebarCommand(String command, String... expected) {
    RebarRunConfiguration configuration = new RebarRunConfiguration("rebar", getProject());
    configuration.setCommand(command);

    List<String> parameters = RebarRunningStateUtil.getRebarCommandLine(configuration).getParametersList().getList();
    // The rebar escript is the first parameter, the rebar command follows it.
    assertEquals(RebarSettings.getInstance(getProject()).getRebarEscriptPath(), parameters.get(0));
    assertEquals(List.of(expected), parameters.subList(1, parameters.size()));
  }

  public void testCommandLineWithoutParentEnvironment() {
    GeneralCommandLine commandLine = getCommandLineWithEnvironment(false);
    assertEquals(GeneralCommandLine.ParentEnvironmentType.NONE, commandLine.getParentEnvironmentType());
    assertEquals("bar", commandLine.getEffectiveEnvironment().get("FOO"));
  }

  public void testCommandLineWithParentEnvironment() {
    GeneralCommandLine commandLine = getCommandLineWithEnvironment(true);
    assertEquals(GeneralCommandLine.ParentEnvironmentType.CONSOLE, commandLine.getParentEnvironmentType());
    assertEquals("bar", commandLine.getEffectiveEnvironment().get("FOO"));
  }

  private GeneralCommandLine getCommandLineWithEnvironment(boolean passParentEnvs) {
    RebarRunConfiguration configuration = new RebarRunConfiguration("rebar", getProject());
    configuration.setCommand("compile");
    configuration.setEnvData(EnvironmentVariablesData.create(Map.of("FOO", "bar"), passParentEnvs));
    return RebarRunningStateUtil.getRebarCommandLine(configuration);
  }

  public void testEmptyRebarPathNotificationOffersConfigure() {
    List<Notification> notifications = new ArrayList<>();
    getProject().getMessageBus().connect(getTestRootDisposable()).subscribe(Notifications.TOPIC, new Notifications() {
      @Override
      public void notify(Notification notification) {
        notifications.add(notification);
      }
    });
    try {
      RebarRunningStateUtil.runRebar(getProject(), new GeneralCommandLine());
      fail("A command line without an executable must not start");
    }
    catch (ExecutionException ignored) {
    }
    assertSize(1, notifications);
    Notification notification = notifications.get(0);
    assertEquals("Rebar executable path is empty", notification.getContent());
    List<AnAction> actions = notification.getActions();
    assertSize(1, actions);
    assertInstanceOf(actions.get(0), ErlangExternalToolsConfigureAction.class);
  }

  public void testEscriptOfProjectSdk() {
    String sdkPath = ErlangSdkType.getSdkPath(getProject());
    assertNotNull(sdkPath);
    assertEquals(JpsErlangSdkType.getScriptInterpreterExecutable(sdkPath).getAbsolutePath(),
                 RebarRunningStateUtil.findEscriptExecutable(getProject()));
  }

  public void testCommandLineRunsEscriptNextToWrapper() throws IOException {
    File directory = FileUtil.createTempDirectory("rebar_bin", null);
    File rebar3 = createExecutable(directory, "rebar3");
    RebarSettings settings = RebarSettings.getInstance(getProject());
    String oldRebarPath = settings.getRebarPath();
    try {
      settings.setRebarPath(createExecutable(directory, "rebar3.cmd").getPath());
      RebarRunConfiguration configuration = new RebarRunConfiguration("rebar", getProject());
      configuration.setCommand("compile");
      configuration.setSkipDependencies(true);
      // The escript next to the wrapper, and no skip_deps=true, which is for rebar 2 only.
      assertEquals(List.of(rebar3.getPath(), "compile"),
                   RebarRunningStateUtil.getRebarCommandLine(configuration).getParametersList().getList());
    }
    finally {
      settings.setRebarPath(oldRebarPath);
    }
  }

  // The sh script that `rebar3 local install` writes to ~/.cache/rebar3/bin is not an escript: it runs erl from PATH.
  public void testCommandLineRunsLocalInstallScriptWithSdkFirstOnPath() throws IOException {
    File directory = FileUtil.createTempDirectory("rebar_bin", null);
    File script = createExecutable(directory, "rebar3", "#!/usr/bin/env sh\n## Rebar3 3.28.0\nREBAR3_VSN=${REBAR3_VSN:-3.28.0}\n" +
                                                         "erl -pz /cache/vsns/${REBAR3_VSN}/lib/*/ebin +sbtu +A1 -noshell " +
                                                         "-boot start_clean -s rebar3 main $REBAR3_ERL_ARGS -extra \"$@\"\n");
    GeneralCommandLine commandLine = getCompileCommandLine(script);
    assertEquals(script.getPath(), commandLine.getExePath());
    assertEquals(List.of("compile"), commandLine.getParametersList().getList());
    String sdkBin = JpsErlangSdkType.getByteCodeInterpreterExecutable(ErlangSdkType.getSdkPath(getProject())).getParent();
    String path = commandLine.getEffectiveEnvironment().get("PATH");
    assertTrue(path, path.startsWith(sdkBin + File.pathSeparator));
  }

  // Without the system environment the script still needs the IDE's PATH: `#!/usr/bin/env sh` looks sh up on it.
  public void testCommandLineRunsLocalInstallScriptWithIdePathWithoutSystemEnvironment() throws IOException {
    File directory = FileUtil.createTempDirectory("rebar_bin", null);
    File script = createExecutable(directory, "rebar3", "#!/usr/bin/env sh\nerl -s rebar3 main -extra \"$@\"\n");
    RebarSettings settings = RebarSettings.getInstance(getProject());
    String oldRebarPath = settings.getRebarPath();
    try {
      settings.setRebarPath(script.getPath());
      RebarRunConfiguration configuration = new RebarRunConfiguration("rebar", getProject());
      configuration.setCommand("compile");
      configuration.setEnvData(EnvironmentVariablesData.create(Map.of("FOO", "bar"), false));
      GeneralCommandLine commandLine = RebarRunningStateUtil.getRebarCommandLine(configuration);
      String sdkBin = JpsErlangSdkType.getByteCodeInterpreterExecutable(ErlangSdkType.getSdkPath(getProject())).getParent();
      String idePath = EnvironmentUtil.getValue("PATH");
      assertNotNull(idePath);
      assertEquals(sdkBin + File.pathSeparator + idePath, commandLine.getEffectiveEnvironment().get("PATH"));
    }
    finally {
      settings.setRebarPath(oldRebarPath);
    }
  }

  public void testCommandLineRunsEscriptWithSdkEscript() throws IOException {
    File directory = FileUtil.createTempDirectory("rebar_bin", null);
    File escript = createExecutable(directory, "rebar3", "#!/usr/bin/env escript\n%% Rebar3 3.28.0\n%%! +sbtu +A1\n");
    GeneralCommandLine commandLine = getCompileCommandLine(escript);
    assertEquals(RebarRunningStateUtil.findEscriptExecutable(getProject()), commandLine.getExePath());
    assertEquals(List.of(escript.getPath(), "compile"), commandLine.getParametersList().getList());
  }

  private GeneralCommandLine getCompileCommandLine(File rebar) {
    RebarSettings settings = RebarSettings.getInstance(getProject());
    String oldRebarPath = settings.getRebarPath();
    try {
      settings.setRebarPath(rebar.getPath());
      RebarRunConfiguration configuration = new RebarRunConfiguration("rebar", getProject());
      configuration.setCommand("compile");
      return RebarRunningStateUtil.getRebarCommandLine(configuration);
    }
    finally {
      settings.setRebarPath(oldRebarPath);
    }
  }

  public void testRebarPathIgnoresDirectoryNamedRebar3() throws Exception {
    File directory = FileUtil.createTempDirectory("rebar_project", null);
    File rebar3 = new File(directory, "rebar3");
    assertTrue(rebar3.mkdir());
    String rebarPath =
      ApplicationManager.getApplication().executeOnPooledThread(() -> RebarRunningStateUtil.getRebarPath(directory.getPath())).get();
    assertFalse(rebarPath, rebar3.getPath().equals(rebarPath));
  }

  public void testRebarPathInDirectory() throws Exception {
    File directory = FileUtil.createTempDirectory("rebar_project", null);
    File rebar3 = createExecutable(directory, "rebar3");
    assertEquals(rebar3.getPath(),
                 ApplicationManager.getApplication().executeOnPooledThread(() -> RebarRunningStateUtil.getRebarPath(directory.getPath())).get());
  }

  public void testFindInPathWithWindowsExtension() throws IOException {
    File directory = FileUtil.createTempDirectory("otp_bin", null);
    File escript = createExecutable(directory, "escript.exe");
    assertEquals(escript, RebarRunningStateUtil.findInPath("escript", directory.getPath(), WINDOWS_EXTENSIONS));
  }

  public void testFindInPathPrefersNameWithoutExtension() throws IOException {
    File directory = FileUtil.createTempDirectory("rebar_bin", null);
    createExecutable(directory, "rebar3.cmd");
    File rebar3 = createExecutable(directory, "rebar3");
    assertEquals(rebar3, RebarRunningStateUtil.findInPath("rebar3", directory.getPath(), WINDOWS_EXTENSIONS));
  }

  public void testFindInPathSearchesEveryDirectory() throws IOException {
    File empty = FileUtil.createTempDirectory("empty_bin", null);
    File directory = FileUtil.createTempDirectory("otp_bin", null);
    File escript = createExecutable(directory, "escript");
    String path = empty.getPath() + File.pathSeparator + directory.getPath();
    assertEquals(escript, RebarRunningStateUtil.findInPath("escript", path, List.of()));
  }

  public void testFindInPathNotFound() throws IOException {
    File directory = FileUtil.createTempDirectory("otp_bin", null);
    createExecutable(directory, "escript.exe");
    assertNull(RebarRunningStateUtil.findInPath("escript", directory.getPath(), List.of()));
    assertNull(RebarRunningStateUtil.findInPath("escript", null, WINDOWS_EXTENSIONS));
  }

  private static File createExecutable(File directory, String name) throws IOException {
    return createExecutable(directory, name, "");
  }

  private static File createExecutable(File directory, String name, String text) throws IOException {
    File file = new File(directory, name);
    FileUtil.writeToFile(file, text);
    FileUtil.setExecutable(file);
    return file;
  }
}
