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
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Locale;
import java.util.Map;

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

  public void testNonUtf8LocaleUsesInstalledUtf8LocaleOnLinux() {
    Assume.assumeTrue("Linux locale check", SystemInfo.isLinux);
    Locale previous = Locale.getDefault();
    try {
      Locale.setDefault(Locale.forLanguageTag("sr-ME"));
      GeneralCommandLine commandLine = commandLineWithParentEnvironment(Map.of("LANG", "C"));
      ErlangConsoleCommandLineState.setUtf8Locale(commandLine);

      String lcCtype = commandLine.getEnvironment().get("LC_CTYPE");
      assertTrue(lcCtype, lcCtype != null && lcCtype.endsWith(".UTF-8"));
      assertFalse("Uninstalled locale sr_ME.UTF-8 should not be selected", "sr_ME.UTF-8".equals(lcCtype));
    }
    finally {
      Locale.setDefault(previous);
    }
  }

  public void testEnUsUtf8IsSelectedWhenCUtf8IsUnavailable() throws IOException {
    Path localeDir = Files.createTempDirectory("erlang-locale-dir");
    Path archive = localeDir.resolve("locale-archive");
    writeLocaleArchive(archive, ByteOrder.LITTLE_ENDIAN, List.of("en_US.utf8"));
    Locale previous = Locale.getDefault();
    try {
      Locale.setDefault(Locale.US);
      GeneralCommandLine commandLine = commandLineWithParentEnvironment(Map.of("LANG", "C"));
      ErlangConsoleCommandLineState.setUtf8Locale(
        commandLine, () -> ErlangConsoleCommandLineState.readLinuxInstalledLocales(localeDir, archive));
      assertEquals("en_US.UTF-8", commandLine.getEnvironment().get("LC_CTYPE"));
    }
    finally {
      Locale.setDefault(previous);
      Files.deleteIfExists(archive);
      Files.deleteIfExists(localeDir);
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

  public void testNonUtf8LocaleOnNonLinuxUsesEnvironmentUtil() {
    Locale previous = Locale.getDefault();
    try {
      Locale.setDefault(Locale.US);
      GeneralCommandLine commandLine = commandLineWithParentEnvironment(Map.of("LANG", "C"));
      ErlangConsoleCommandLineState.setUtf8Locale(commandLine, null);
      assertEquals("en_US.UTF-8", commandLine.getEnvironment().get("LC_CTYPE"));
    }
    finally {
      Locale.setDefault(previous);
    }
  }

  public void testReadLinuxInstalledLocalesHandlesDirArchiveAndInvalidFiles() throws IOException {
    Path localeDir = Files.createTempDirectory("erlang-locale-test");
    Path cUtf8Dir = Files.createDirectories(localeDir.resolve("C.utf8"));
    Path ctypeFile = Files.writeString(cUtf8Dir.resolve("LC_CTYPE"), "stub");
    Path emptyDir = Files.createDirectories(localeDir.resolve("ignored_dir"));
    Path beArchive = localeDir.resolve("be-archive");
    writeLocaleArchive(beArchive, ByteOrder.BIG_ENDIAN, List.of("fr_FR.utf8"));
    Path shortArchive = Files.write(localeDir.resolve("short-archive"), new byte[10]);
    Path badMagicArchive = Files.write(localeDir.resolve("bad-magic"), new byte[64]);
    Path badBoundsArchive = localeDir.resolve("bad-bounds");
    ByteBuffer badBounds = ByteBuffer.allocate(64).order(ByteOrder.LITTLE_ENDIAN);
    badBounds.putInt(0, 0xde020109);
    badBounds.putInt(8, 56);
    badBounds.putInt(16, 100);
    Files.write(badBoundsArchive, badBounds.array());

    try {
      List<String> fromDirAndBe = ErlangConsoleCommandLineState.readLinuxInstalledLocales(localeDir, beArchive);
      assertTrue(fromDirAndBe.contains("C.utf8"));
      assertTrue(fromDirAndBe.contains("fr_FR.utf8"));
      assertFalse(fromDirAndBe.contains("ignored_dir"));

      Path missing = localeDir.resolve("does-not-exist");
      assertEmpty(ErlangConsoleCommandLineState.readLinuxInstalledLocales(missing, missing));
      assertEmpty(ErlangConsoleCommandLineState.readLinuxInstalledLocales(missing, shortArchive));
      assertEmpty(ErlangConsoleCommandLineState.readLinuxInstalledLocales(missing, badMagicArchive));
      assertEmpty(ErlangConsoleCommandLineState.readLinuxInstalledLocales(missing, badBoundsArchive));
    }
    finally {
      Files.deleteIfExists(ctypeFile);
      Files.deleteIfExists(cUtf8Dir);
      Files.deleteIfExists(emptyDir);
      Files.deleteIfExists(beArchive);
      Files.deleteIfExists(shortArchive);
      Files.deleteIfExists(badMagicArchive);
      Files.deleteIfExists(badBoundsArchive);
      Files.deleteIfExists(localeDir);
    }
  }

  private static void writeLocaleArchive(Path target, ByteOrder order, List<String> names) throws IOException {
    int headerSize = 56;
    int hashEntries = names.size() + 1; // include one inactive slot
    int nameHashOffset = headerSize;
    int stringOffset = nameHashOffset + hashEntries * 12;

    StringBuilder strings = new StringBuilder();
    int[] nameOffsets = new int[names.size()];
    for (int i = 0; i < names.size(); i++) {
      nameOffsets[i] = stringOffset + strings.length();
      strings.append(names.get(i)).append('\0');
    }
    byte[] stringBytes = strings.toString().getBytes(StandardCharsets.ISO_8859_1);

    ByteBuffer buffer = ByteBuffer.allocate(stringOffset + stringBytes.length).order(order);
    buffer.putInt(0, 0xde020109);
    buffer.putInt(8, nameHashOffset);
    buffer.putInt(12, names.size());
    buffer.putInt(16, hashEntries);
    buffer.putInt(20, stringOffset);
    buffer.putInt(24, stringBytes.length);
    buffer.putInt(28, stringBytes.length);
    for (int i = 0; i < names.size(); i++) {
      int entryOffset = nameHashOffset + i * 12;
      buffer.putInt(entryOffset, i + 1);
      buffer.putInt(entryOffset + 4, nameOffsets[i]);
      buffer.putInt(entryOffset + 8, 1);
    }
    buffer.position(stringOffset);
    buffer.put(stringBytes);
    Files.write(target, buffer.array());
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
