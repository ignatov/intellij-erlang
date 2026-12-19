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

import com.intellij.execution.ExecutionException;
import com.intellij.execution.configurations.GeneralCommandLine;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.util.SystemInfo;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.junit.Assume;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

public class ErlangConsoleCommandLineStateTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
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

  public void testConsoleArgWithQuotedSpace() throws ExecutionException {
    assertConsoleArgs("-pa \"C:\\Program Files\\app\\ebin\" -sname node",
                      "-pa", "C:\\Program Files\\app\\ebin", "-sname", "node");
  }

  public void testConsoleArgsAreSplitOnSpaces() throws ExecutionException {
    assertConsoleArgs("-sname node  +P 1000", "-sname", "node", "+P", "1000");
  }

  public void testConsoleStartsWithUtf8Locale() throws ExecutionException {
    ErlangConsoleRunConfiguration configuration = new ErlangConsoleRunConfiguration("console", getProject());
    configuration.getConfigurationModule().setModule(getModule());

    GeneralCommandLine commandLine = ErlangConsoleCommandLineState.createCommandLine(configuration);
    assertEquals(StandardCharsets.UTF_8, commandLine.getCharset());
    String ctype = ErlangConsoleCommandLineState.getLocaleCharacterType(commandLine.getEffectiveEnvironment());
    assertTrue(ctype, ErlangConsoleCommandLineState.isUtf8Locale(ctype));
  }

  public void testNonUtf8LocaleIsReplaced() {
    GeneralCommandLine commandLine = commandLineWithParentEnvironment(Map.of("LANG", "C"));
    ErlangConsoleCommandLineState.setUtf8Locale(commandLine);
    assertTrue(commandLine.getEnvironment().get("LC_CTYPE"), commandLine.getEnvironment().get("LC_CTYPE").endsWith(".UTF-8"));
  }

  public void testMissingLocaleIsReplaced() {
    GeneralCommandLine commandLine = commandLineWithParentEnvironment(Map.of());
    ErlangConsoleCommandLineState.setUtf8Locale(commandLine);
    assertTrue(commandLine.getEnvironment().get("LC_CTYPE"), commandLine.getEnvironment().get("LC_CTYPE").endsWith(".UTF-8"));
  }

  public void testNonUtf8LcAllIsReplaced() {
    GeneralCommandLine commandLine = commandLineWithParentEnvironment(Map.of("LC_ALL", "C", "LC_CTYPE", "sv_SE.UTF-8"));
    ErlangConsoleCommandLineState.setUtf8Locale(commandLine);
    Map<String, String> environment = commandLine.getEnvironment();
    assertTrue(environment.get("LC_ALL"), environment.get("LC_ALL").endsWith(".UTF-8"));
    assertEquals(environment.get("LC_ALL"), environment.get("LC_CTYPE"));
  }

  public void testUtf8LocaleIsKept() {
    GeneralCommandLine commandLine = commandLineWithParentEnvironment(Map.of("LANG", "C", "LC_CTYPE", "sv_SE.utf8"));
    ErlangConsoleCommandLineState.setUtf8Locale(commandLine);
    assertEquals(Map.of("LANG", "C", "LC_CTYPE", "sv_SE.utf8"), commandLine.getEnvironment());
  }

  public void testNonUtf8LocaleUsesInstalledUtf8LocaleOnLinux() throws IOException, InterruptedException {
    Assume.assumeTrue("Linux locale check", SystemInfo.isLinux);
    Locale uninstalled = findUninstalledJvmLocale();
    Assume.assumeNotNull("No uninstalled JVM locale found on this system", uninstalled);

    Locale previous = Locale.getDefault();
    try {
      Locale.setDefault(uninstalled);
      GeneralCommandLine commandLine = commandLineWithParentEnvironment(Map.of("LANG", "C"));
      ErlangConsoleCommandLineState.setUtf8Locale(commandLine);

      String lcCtype = commandLine.getEnvironment().get("LC_CTYPE");
      String charmap = runLocaleCharmap(commandLine.getEffectiveEnvironment());
      assertEquals("LC_CTYPE=" + lcCtype + " is not an installed UTF-8 locale", "UTF-8", charmap);
    }
    finally {
      Locale.setDefault(previous);
    }
  }

  public void testSelectInstalledUtf8Locale() {
    assertEquals("sv_SE.UTF-8",
                 ErlangConsoleCommandLineState.selectInstalledUtf8Locale("sv_SE.UTF-8", List.of("C", "C.utf8", "sv_SE.utf8")));
    assertEquals("C.UTF-8",
                 ErlangConsoleCommandLineState.selectInstalledUtf8Locale("sv_SE.UTF-8", List.of("C", "C.utf8", "POSIX", "en_US.utf8")));
    assertEquals("en_US.UTF-8",
                 ErlangConsoleCommandLineState.selectInstalledUtf8Locale("sv_SE.UTF-8", List.of("C", "POSIX", "en_US.utf8")));
    assertEquals("de_DE.UTF-8",
                 ErlangConsoleCommandLineState.selectInstalledUtf8Locale("sv_SE.UTF-8", List.of("C", "POSIX", "de_DE.utf8")));
    assertEquals("C.UTF-8",
                 ErlangConsoleCommandLineState.selectInstalledUtf8Locale("sr_RS.UTF-8", List.of("C", "C.utf8", "sr_RS.utf8@latin")));
    assertEquals("C.UTF-8",
                 ErlangConsoleCommandLineState.selectInstalledUtf8Locale("sv_SE.UTF-8", List.of("C", "POSIX", "en_US.iso88591")));
    assertEquals("C.UTF-8",
                 ErlangConsoleCommandLineState.selectInstalledUtf8Locale("sv_SE.UTF-8", List.of()));
  }

  public void testInstalledLocalesNotQueriedWhenLocaleAlreadyUtf8() {
    GeneralCommandLine commandLine = commandLineWithParentEnvironment(Map.of("LANG", "C", "LC_CTYPE", "sv_SE.utf8"));
    ErlangConsoleCommandLineState.setUtf8Locale(commandLine, () -> {
      fail("Installed locales should not be queried when locale is already UTF-8");
      return List.of();
    });
    assertEquals(Map.of("LANG", "C", "LC_CTYPE", "sv_SE.utf8"), commandLine.getEnvironment());
  }

  public void testNonUtf8LcAllUsesInstalledUtf8Locale() {
    GeneralCommandLine commandLine = commandLineWithParentEnvironment(Map.of("LC_ALL", "C", "LC_CTYPE", "sv_SE.UTF-8"));
    ErlangConsoleCommandLineState.setUtf8Locale(commandLine, () -> List.of("C", "C.utf8", "POSIX"));
    assertEquals("C.UTF-8", commandLine.getEnvironment().get("LC_CTYPE"));
    assertEquals("C.UTF-8", commandLine.getEnvironment().get("LC_ALL"));
  }

  private static Locale findUninstalledJvmLocale() throws IOException, InterruptedException {
    Process process = new ProcessBuilder("locale", "-a").start();
    String output = new String(process.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    assertEquals(0, process.waitFor());
    Set<String> installed = new HashSet<>();
    for (String line : output.split("\\R")) {
      String trimmed = line.trim();
      int dot = trimmed.indexOf('.');
      if (dot >= 0) trimmed = trimmed.substring(0, dot);
      int at = trimmed.indexOf('@');
      if (at >= 0) trimmed = trimmed.substring(0, at);
      if (!trimmed.isEmpty()) installed.add(trimmed);
    }
    for (Locale locale : Locale.getAvailableLocales()) {
      String language = locale.getLanguage();
      String country = locale.getCountry();
      if (!language.isEmpty() && !country.isEmpty()) {
        String name = language + "_" + country;
        if (locale.toString().equals(name) && !installed.contains(name)) {
          return locale;
        }
      }
    }
    return null;
  }

  private static String runLocaleCharmap(Map<String, String> environment) throws IOException, InterruptedException {
    ProcessBuilder pb = new ProcessBuilder("locale", "charmap");
    pb.environment().clear();
    String path = System.getenv("PATH");
    if (path != null) pb.environment().put("PATH", path);
    pb.environment().putAll(environment);
    Process process = pb.start();
    String output = new String(process.getInputStream().readAllBytes(), StandardCharsets.UTF_8).trim();
    assertEquals(0, process.waitFor());
    return output;
  }

  private static GeneralCommandLine commandLineWithParentEnvironment(Map<String, String> environment) {
    // The variables stand for the inherited environment of the IDE, which the test cannot change.
    return new GeneralCommandLine("erl")
      .withParentEnvironmentType(GeneralCommandLine.ParentEnvironmentType.NONE)
      .withEnvironment(environment);
  }

  private void assertConsoleArgs(String consoleArgs, String... expected) throws ExecutionException {
    ErlangConsoleRunConfiguration configuration = new ErlangConsoleRunConfiguration("console", getProject());
    configuration.getConfigurationModule().setModule(getModule());
    configuration.setConsoleArgs(consoleArgs);

    List<String> parameters = ErlangConsoleCommandLineState.createCommandLine(configuration).getParametersList().getList();
    // The console arguments are the first parameters of the command line, the code path follows them.
    assertEquals(List.of(expected), parameters.subList(0, expected.length));
    assertEquals(ErlangConsoleUtil.getCodePath(getProject(), getModule(), false),
                 parameters.subList(expected.length, parameters.size()));
  }
}
