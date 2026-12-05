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


package org.intellij.erlang.jps;

import com.intellij.openapi.util.SystemInfo;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.testFramework.JUnit38AssumeSupportRunner;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.jps.model.ErlangCompilerOptions;
import org.intellij.erlang.jps.model.JpsErlangSdkType;
import org.intellij.erlang.jps.rebar.JpsRebarConfigurationExtension;
import org.intellij.erlang.jps.rebar.RebarBuilder;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.jps.model.module.JpsModule;
import org.jetbrains.jps.util.JpsPathUtil;
import org.junit.Assume;
import org.junit.runner.RunWith;

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.List;

/**
 * Builds a rebar3 application with "Compile project with rebar" turned on. The tests that run rebar need the rebar3
 * escript in the rebar.path system property and are skipped without it.
 */
@RunWith(JUnit38AssumeSupportRunner.class)
public class RebarBuilderTest extends ErlangJpsBuildTestCase {
  private static final String APP_SRC = "{application, app1, [{description, \"app1\"}, {vsn, \"1.0.0\"}, {registered, []}, " +
                                        "{applications, [kernel, stdlib]}, {env, []}]}.";
  private static final String MODULE = "-module(app1_mod).\n-export([hello/0]).\nhello() -> ok.\n";

  public void testRebar3CompilesApplicationIntoBuildDirectory() {
    useRebar(requireRebarPath());
    createRebarApp("{erl_opts, []}.");
    rebuildAll();

    // rebar3 writes the application to _build/default/lib/<app>/ebin.
    assertSameElements(listFiles(appPath("_build/default/lib/app1/ebin")), "app1.app", "app1_mod.beam");
    // erlc doesn't compile the module and nothing is copied to the module output directory, so the IDE run
    // configurations, which put the module output on the code path, don't see these beams (#1016).
    assertEmpty(listFiles(getAbsolutePath("out/production/m")));
  }

  public void testDebugInfoOptionAddsDebugInfoToRebarBuild() throws IOException {
    String rebarPath = requireRebarPath();
    createRebarApp("{erl_opts, [no_debug_info]}.");
    String beam = appPath("_build/default/lib/app1/ebin/app1_mod.beam");

    useRebar(rebarPath).myAddDebugInfoEnabled = false;
    rebuildAll();
    assertFalse("erl_opts has no_debug_info", hasAbstractCode(beam));

    FileUtil.delete(new File(appPath("_build")));
    useRebar(rebarPath).myAddDebugInfoEnabled = true;
    rebuildAll();
    assertTrue("'Add debug info' should override no_debug_info in erl_opts", hasAbstractCode(beam));
  }

  public void testRebar3CompileErrorFailsBuild() {
    useRebar(requireRebarPath());
    createRebarApp("{erl_opts, []}.");
    createFile("app1/src/bad.erl", "-module(bad).\nfoo( -> ok.\n");
    BuildResult result = rebuildAllWithoutAssertions();

    assertTrue(ContainerUtil.exists(result.getErrorMessages(), m -> m.getMessageText().contains("Rebar process finished with exit code 1")));
    // rebar3 prints compiler errors in its multi-line "rich" format, which the builder reports as an info message.
    assertTrue(ContainerUtil.exists(result.getInfoMessages(), m -> m.getMessageText().contains("syntax error before: '->'")));
    assertFalse(new File(appPath("_build/default/lib/app1/ebin/bad.beam")).exists());
  }

  // The rebar3 docs tell Windows users to create rebar3.cmd next to the rebar3 escript. The build runs the escript next to
  // the wrapper, so this works on every OS: the wrapper itself is never run.
  public void testRebar3CmdWrapperRunsEscriptNextToIt() throws IOException {
    File binDirectory = new File(getAbsolutePath("rebar_bin"));
    FileUtil.copy(new File(requireRebarPath()), new File(binDirectory, "rebar3"));
    File wrapper = new File(binDirectory, "rebar3.cmd");
    FileUtil.writeToFile(wrapper, "@echo off\r\nsetlocal\r\nset rebarscript=%~f0\r\nescript.exe \"%rebarscript:.cmd=%\" %*\r\n");
    useRebar(wrapper.getPath());
    createRebarApp("{erl_opts, []}.");
    rebuildAll();

    assertSameElements(listFiles(appPath("_build/default/lib/app1/ebin")), "app1.app", "app1_mod.beam");
  }

  // `rebar3 local install` writes ~/.cache/rebar3/bin/rebar3, a sh script that runs erl, not an escript (#1233). The build
  // runs it directly. rebar3 has no local install on Windows, and Windows has no sh, so there is nothing to build there.
  public void testRebar3LocalInstallScriptCompilesApplication() throws IOException {
    String rebarPath = requireRebarPath();
    if (SystemInfo.isWindows) return;
    File cacheDirectory = new File(getAbsolutePath("rebar_cache"));
    String escript = JpsErlangSdkType.getScriptInterpreterExecutable(getErlangSdkPath()).getAbsolutePath();
    ProcessBuilder localInstall = new ProcessBuilder(escript, rebarPath, "local", "install").redirectErrorStream(true);
    localInstall.environment().put("REBAR_CACHE_DIR", cacheDirectory.getPath());
    assertProcessSucceeds(localInstall);
    String script = FileUtil.loadFile(new File(cacheDirectory, "bin/rebar3"));
    assertTrue(script, script.startsWith("#!/usr/bin/env sh"));

    useRebar(new File(cacheDirectory, "bin/rebar3").getPath());
    createRebarApp("{erl_opts, []}.");
    rebuildAll();

    assertSameElements(listFiles(appPath("_build/default/lib/app1/ebin")), "app1.app", "app1_mod.beam");
  }

  // A rebar script that runs erl gets the bin directory of the module's Erlang SDK first on PATH. Not on Windows: no sh.
  public void testRebarScriptRunsErlOfSdk() throws IOException {
    if (SystemInfo.isWindows) return;
    File script = new File(getAbsolutePath("rebar_bin/rebar3"));
    FileUtil.writeToFile(script, "#!/bin/sh\ncommand -v erl > erl_path.txt\n");
    FileUtil.setExecutable(script);
    useRebar(script.getPath());
    createRebarApp("{erl_opts, []}.");
    rebuildAllWithoutAssertions();

    File erlPath = new File(appPath("erl_path.txt"));
    assertTrue("The rebar script did not run", erlPath.isFile());
    assertEquals(JpsErlangSdkType.getByteCodeInterpreterExecutable(getErlangSdkPath()).getPath(), FileUtil.loadFile(erlPath).trim());
  }

  // #1999: a leex source added after the first build is compiled by rebar3 on the next Build.
  public void testRebarRunsAfterXrlSourceIsAdded() {
    useRebar(requireRebarPath());
    createRebarApp("{erl_opts, []}.");
    rebuildAll();

    createFile("app1/src/app1_lexer.xrl", "Definitions.\nD = [0-9]\nRules.\n{D}+ : {token, {int, TokenLine, TokenChars}}.\nErlang code.\n");
    makeAll();

    assertTrue("rebar3 did not compile the new .xrl source",
               new File(appPath("_build/default/lib/app1/ebin/app1_lexer.beam")).exists());
  }

  // #1999: Build runs rebar after rebar.config changed. Not on Windows: no sh.
  public void testRebarRunsAfterRebarConfigChanges() throws IOException {
    if (SystemInfo.isWindows) return;
    File runs = useCountingRebarScript();
    createRebarApp("{erl_opts, []}.");
    rebuildAllWithoutAssertions();
    assertEquals(1, FileUtil.loadLines(runs).size());

    changeFile("app1/rebar.config", "{erl_opts, [debug_info]}.");
    makeAll();

    assertEquals("rebar did not run after rebar.config changed", 2, FileUtil.loadLines(runs).size());
  }

  // Control for the test above: a changed .erl source makes Build run rebar. Not on Windows: no sh.
  public void testRebarRunsAfterErlSourceChanges() throws IOException {
    if (SystemInfo.isWindows) return;
    File runs = useCountingRebarScript();
    createRebarApp("{erl_opts, []}.");
    rebuildAllWithoutAssertions();
    assertEquals(1, FileUtil.loadLines(runs).size());

    changeFile("app1/src/app1_mod.erl", MODULE + "bye() -> ok.\n");
    makeAll();

    assertEquals(2, FileUtil.loadLines(runs).size());
  }

  // Rewrites a file and moves its timestamp forward, so that the build sees it as changed whatever the timestamp resolution.
  private void changeFile(@NotNull String relativePath, @NotNull String text) {
    File file = new File(createFile(relativePath, text));
    assertTrue(file.setLastModified(file.lastModified() + 10_000));
  }

  // A rebar script that appends a line to rebar_runs.txt in the content root each time it runs.
  @NotNull
  private File useCountingRebarScript() throws IOException {
    File script = new File(getAbsolutePath("rebar_bin/rebar3"));
    FileUtil.writeToFile(script, "#!/bin/sh\necho run >> rebar_runs.txt\n");
    FileUtil.setExecutable(script);
    useRebar(script.getPath());
    return new File(appPath("rebar_runs.txt"));
  }

  public void testRebarPathNotSetFailsBuild() {
    useRebar("");
    createRebarApp("{erl_opts, []}.");
    BuildResult result = rebuildAllWithoutAssertions();
    assertTrue(ContainerUtil.exists(result.getErrorMessages(), m -> m.getMessageText().equals("Rebar path is not set")));
    assertEmpty(listFiles(getAbsolutePath("out/production/m")));
  }

  private static void assertProcessSucceeds(@NotNull ProcessBuilder processBuilder) throws IOException {
    Process process = processBuilder.start();
    try {
      String output = new String(process.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
      assertEquals(output, 0, process.waitFor());
    }
    catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IOException(e);
    }
  }

  @NotNull
  private static String requireRebarPath() {
    String rebarPath = RebarBuilder.getTestsRebarPath();
    Assume.assumeTrue("Set the rebar.path system property to the rebar3 escript to run this test", rebarPath != null);
    assertTrue("rebar.path is set to " + rebarPath + ", which is not a file", new File(rebarPath).isFile());
    return rebarPath;
  }

  @NotNull
  private ErlangCompilerOptions useRebar(@NotNull String rebarPath) {
    ErlangCompilerOptions options = setCompilerOptions();
    options.myUseRebarCompiler = true;
    JpsRebarConfigurationExtension.getOrCreateExtension(myModel.getProject()).getRebarSettingsState().myRebarPath = rebarPath;
    return options;
  }

  // An OTP application in app1/ with rebar.config, src/app1.app.src and src/app1_mod.erl. Module "m" has the content
  // root app1/ and the source root app1/src, as after the rebar import, and the output directory out/production/m.
  private void createRebarApp(@NotNull String rebarConfig) {
    String rebarConfigPath = createFile("app1/rebar.config", rebarConfig);
    String appDir = new File(rebarConfigPath).getParent();
    createFile("app1/src/app1.app.src", APP_SRC);
    createFile("app1/src/app1_mod.erl", MODULE);
    addModule("m", appDir + "/src");
    JpsModule module = myModel.getProject().findModuleByName("m");
    assertNotNull(module);
    module.getContentRootsList().removeUrl(JpsPathUtil.pathToUrl(appDir + "/src"));
    module.getContentRootsList().addUrl(JpsPathUtil.pathToUrl(appDir));
  }

  @NotNull
  private String appPath(@NotNull String relativePath) {
    return getAbsolutePath("app1/" + relativePath);
  }

  @NotNull
  private static List<String> listFiles(@NotNull String directory) {
    String[] names = new File(directory).list();
    return names != null ? Arrays.asList(names) : List.of();
  }

  private static boolean hasAbstractCode(@NotNull String beamPath) throws IOException {
    String erl = JpsErlangSdkType.getByteCodeInterpreterExecutable(getErlangSdkPath()).getAbsolutePath();
    String eval = "[F] = init:get_plain_arguments(), {ok, {_, [{abstract_code, A}]}} = beam_lib:chunks(F, [abstract_code]), " +
                  "io:put_chars(atom_to_list(A =/= no_abstract_code)), halt().";
    Process process = new ProcessBuilder(erl, "-noshell", "-eval", eval, "-extra", beamPath).redirectErrorStream(true).start();
    try {
      String output = new String(process.getInputStream().readAllBytes(), StandardCharsets.UTF_8).trim();
      assertEquals("erl output: " + output, 0, process.waitFor());
      assertTrue("erl output: " + output, output.equals("true") || output.equals("false"));
      return Boolean.parseBoolean(output);
    }
    catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IOException(e);
    }
  }
}
