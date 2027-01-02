/*
 * Copyright 2012-2014 Sergey Ignatov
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
import com.intellij.execution.configurations.CommandLineState;
import com.intellij.execution.configurations.GeneralCommandLine;
import com.intellij.execution.filters.TextConsoleBuilder;
import com.intellij.execution.filters.TextConsoleBuilderImpl;
import com.intellij.execution.process.OSProcessHandler;
import com.intellij.execution.process.ProcessHandler;
import com.intellij.execution.process.ProcessTerminatedListener;
import com.intellij.execution.runners.ExecutionEnvironment;
import com.intellij.execution.ui.ConsoleView;
import com.intellij.openapi.module.Module;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.util.SystemInfo;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.util.EnvironmentUtil;
import com.intellij.util.execution.ParametersListUtil;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;
import org.jetbrains.annotations.VisibleForTesting;

import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.nio.channels.FileChannel;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.function.Supplier;
import java.util.stream.Stream;

public class ErlangConsoleCommandLineState extends CommandLineState {
  private static final String C_UTF8_LOCALE = "C.UTF-8";
  private static final String EN_US_UTF8_LOCALE = "en_US.UTF-8";
  private static final Path DEFAULT_LINUX_LOCALE_DIR = Path.of("/usr/lib/locale");
  private static final int LOCALE_ARCHIVE_MAGIC = 0xde020109;
  private static final int LOCALE_ARCHIVE_HEADER_SIZE = 56;
  private static final int MAX_LOCALE_ARCHIVE_SECTION_BYTES = 4 * 1024 * 1024;

  @NotNull private final ErlangConsoleRunConfiguration myConfig;

  public ErlangConsoleCommandLineState(@NotNull ErlangConsoleRunConfiguration config,
                                       @NotNull ExecutionEnvironment env) {
    super(env);
    myConfig = config;
    TextConsoleBuilder consoleBuilder = new TextConsoleBuilderImpl(myConfig.getProject()) {
      @Override
      public @NotNull ConsoleView getConsole() {
        ErlangConsoleView consoleView = new ErlangConsoleView(myConfig.getProject());
        ErlangConsoleUtil.attachFilters(myConfig.getProject(), consoleView);
        return consoleView;
      }
    };
    setConsoleBuilder(consoleBuilder);
  }

  @NotNull
  @Override
  protected ProcessHandler startProcess() throws ExecutionException {
    GeneralCommandLine commandLine = createCommandLine(myConfig);
    OSProcessHandler handler = new OSProcessHandler(commandLine.createProcess(), commandLine.getCommandLineString(),
                                                  commandLine.getCharset());
    ProcessTerminatedListener.attach(handler);
    return handler;
  }

  @VisibleForTesting
  @NotNull
  static GeneralCommandLine createCommandLine(@NotNull ErlangConsoleRunConfiguration config) throws ExecutionException {
    Project project = config.getProject();
    Module module = config.getConfigurationModule().getModule();
    GeneralCommandLine commandLine = new GeneralCommandLine();
    commandLine.setExePath(ErlangConsoleUtil.getErlPath(project, module));
    String consoleArgs = config.getConsoleArgs();
    commandLine.addParameters(ParametersListUtil.parse(consoleArgs));
    commandLine.addParameters(ErlangConsoleUtil.getCodePath(project, module, false));
    commandLine.setWorkDirectory(ErlangConsoleUtil.getWorkingDirPath(project, config.getWorkingDirPath()));
    commandLine.setCharset(StandardCharsets.UTF_8);
    setUtf8Locale(commandLine);
    return commandLine;
  }

  /**
   * erl reads a piped standard input as latin1 unless the locale of its character type is UTF-8,
   * and the console writes the input as UTF-8 (#692).
   * On Linux, EnvironmentUtil.setLocaleEnv does not check OS-installed locales, so pick one from
   * the system locale directory / locale-archive without spawning a subprocess (#2332).
   */
  @VisibleForTesting
  static void setUtf8Locale(@NotNull GeneralCommandLine commandLine) {
    Supplier<List<String>> locales = SystemInfo.isLinux ? () -> readLinuxInstalledLocales(commandLine.getEffectiveEnvironment()) : null;
    setUtf8Locale(commandLine, locales);
  }

  @VisibleForTesting
  static void setUtf8Locale(@NotNull GeneralCommandLine commandLine,
                            @Nullable Supplier<List<String>> installedLocalesSupplier) {
    Map<String, String> inherited = commandLine.getEffectiveEnvironment();
    if (isUtf8Locale(getLocaleCharacterType(inherited))) return;
    Map<String, String> environment = commandLine.getEnvironment();
    String locale = EnvironmentUtil.setLocaleEnv(environment, StandardCharsets.UTF_8);
    if (installedLocalesSupplier != null) {
      locale = selectInstalledUtf8Locale(locale, installedLocalesSupplier.get());
      environment.put("LC_CTYPE", locale);
    }
    // LC_ALL overrides LC_CTYPE.
    if (StringUtil.isNotEmpty(inherited.get("LC_ALL"))) environment.put("LC_ALL", locale);
  }

  @VisibleForTesting
  @NotNull
  static String selectInstalledUtf8Locale(@NotNull String preferred, @NotNull List<String> installedLocales) {
    List<String> installedUtf8 = new ArrayList<>();
    for (String entry : installedLocales) {
      String canonical = canonicalizeUtf8Locale(entry);
      if (canonical != null) installedUtf8.add(canonical);
    }
    String canonicalPreferred = canonicalizeUtf8Locale(preferred);
    if (canonicalPreferred != null && installedUtf8.contains(canonicalPreferred)) return preferred;
    if (installedUtf8.contains(C_UTF8_LOCALE)) return C_UTF8_LOCALE;
    if (installedUtf8.contains(EN_US_UTF8_LOCALE)) return EN_US_UTF8_LOCALE;
    return installedUtf8.isEmpty() ? C_UTF8_LOCALE : installedUtf8.get(0);
  }

  @Nullable
  private static String canonicalizeUtf8Locale(@Nullable String locale) {
    if (locale == null) return null;
    String trimmed = locale.trim();
    int dot = trimmed.indexOf('.');
    if (dot <= 0) return null;
    int at = trimmed.indexOf('@', dot + 1);
    String codeset = at >= 0 ? trimmed.substring(dot + 1, at) : trimmed.substring(dot + 1);
    if (!"UTF8".equals(StringUtil.toUpperCase(codeset).replace("-", ""))) return null;
    String prefix = trimmed.substring(0, dot);
    String modifier = at >= 0 ? trimmed.substring(at) : "";
    return prefix + ".UTF-8" + modifier;
  }

  @NotNull
  private static List<String> readLinuxInstalledLocales(@NotNull Map<String, String> inherited) {
    String archiveEnv = inherited.get("LOCALE_ARCHIVE");
    Path archive = StringUtil.isNotEmpty(archiveEnv) ? Path.of(archiveEnv) : DEFAULT_LINUX_LOCALE_DIR.resolve("locale-archive");
    return readLinuxInstalledLocales(DEFAULT_LINUX_LOCALE_DIR, archive);
  }

  @VisibleForTesting
  @NotNull
  static List<String> readLinuxInstalledLocales(@NotNull Path localeDir, @NotNull Path localeArchive) {
    List<String> locales = new ArrayList<>();
    readLocaleDir(localeDir, locales);
    readLocaleArchive(localeArchive, locales);
    return locales;
  }

  private static void readLocaleDir(@NotNull Path localeDir, @NotNull List<String> result) {
    try (Stream<Path> entries = Files.list(localeDir)) {
      entries.forEach(entry -> {
        if (Files.isRegularFile(entry.resolve("LC_CTYPE"))) {
          Path name = entry.getFileName();
          if (name != null) result.add(name.toString());
        }
      });
    }
    catch (IOException ignored) {
    }
  }

  private static void readLocaleArchive(@NotNull Path archivePath, @NotNull List<String> result) {
    try (FileChannel channel = FileChannel.open(archivePath, StandardOpenOption.READ)) {
      long fileSize = channel.size();
      if (fileSize < LOCALE_ARCHIVE_HEADER_SIZE) return;
      ByteBuffer header = ByteBuffer.allocate(LOCALE_ARCHIVE_HEADER_SIZE);
      if (!readFully(channel, header, 0)) return;
      int rawMagic = header.order(ByteOrder.LITTLE_ENDIAN).getInt(0);
      if (rawMagic == Integer.reverseBytes(LOCALE_ARCHIVE_MAGIC)) {
        header.order(ByteOrder.BIG_ENDIAN);
      }
      else if (rawMagic != LOCALE_ARCHIVE_MAGIC) {
        return;
      }
      long nameHashOffset = Integer.toUnsignedLong(header.getInt(8));
      long nameHashSize = Integer.toUnsignedLong(header.getInt(16));
      long stringOffset = Integer.toUnsignedLong(header.getInt(20));
      long stringUsed = Integer.toUnsignedLong(header.getInt(24));
      long nameHashBytes = nameHashSize * 12L;
      if (nameHashBytes > MAX_LOCALE_ARCHIVE_SECTION_BYTES || stringUsed > MAX_LOCALE_ARCHIVE_SECTION_BYTES ||
          nameHashOffset + nameHashBytes > fileSize || stringOffset + stringUsed > fileSize) {
        return;
      }
      ByteBuffer nameHash = ByteBuffer.allocate((int)nameHashBytes).order(header.order());
      ByteBuffer strings = ByteBuffer.allocate((int)stringUsed);
      if (!readFully(channel, nameHash, nameHashOffset) || !readFully(channel, strings, stringOffset)) return;
      byte[] strBytes = strings.array();
      for (int i = 0; i < (int)nameHashSize; i++) {
        long nameOffset = Integer.toUnsignedLong(nameHash.getInt(i * 12 + 4));
        long locrecOffset = Integer.toUnsignedLong(nameHash.getInt(i * 12 + 8));
        if (nameOffset == 0 || locrecOffset == 0 || nameOffset < stringOffset || nameOffset >= stringOffset + stringUsed) continue;
        int start = (int)(nameOffset - stringOffset);
        int end = start;
        while (end < strBytes.length && strBytes[end] != 0) end++;
        if (end > start) {
          result.add(new String(strBytes, start, end - start, StandardCharsets.ISO_8859_1));
        }
      }
    }
    catch (IOException ignored) {
    }
  }

  private static boolean readFully(@NotNull FileChannel channel, @NotNull ByteBuffer buffer, long position) throws IOException {
    long offset = position;
    while (buffer.hasRemaining()) {
      int read = channel.read(buffer, offset);
      if (read < 0) return false;
      offset += read;
    }
    return true;
  }

  @VisibleForTesting
  @Nullable
  static String getLocaleCharacterType(@NotNull Map<String, String> environment) {
    for (String name : new String[]{"LC_ALL", "LC_CTYPE", "LANG"}) {
      String value = environment.get(name);
      if (StringUtil.isNotEmpty(value)) return value;
    }
    return null;
  }

  @VisibleForTesting
  static boolean isUtf8Locale(@Nullable String locale) {
    return locale != null && StringUtil.toUpperCase(locale).replace("-", "").contains("UTF8");
  }
}
