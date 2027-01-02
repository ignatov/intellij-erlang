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

package org.intellij.erlang.jps.rebar;

import com.intellij.openapi.util.text.StringUtil;
import org.intellij.erlang.jps.model.JpsErlangSdkType;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.io.BufferedReader;
import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Paths;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;

/**
 * How rebar is run, shared by {@link RebarBuilder} and the IDE. It must not depend on the JPS builders
 * (org.jetbrains.jps.incremental), which CLion, Rider and the other small IDEs do not ship, see #2123.
 */
public final class RebarScriptUtil {
  private static final List<String> REBAR_WRAPPER_EXTENSIONS = Arrays.asList(".cmd", ".bat", ".exe", ".ps1");

  private RebarScriptUtil() {
  }

  /**
   * The rebar escript to run with escript for the rebar path of the settings. A wrapper such as rebar3.cmd, which the
   * rebar3 docs tell Windows users to create next to the escript, is not an escript, so the escript next to it (the path
   * without the extension) is used instead. Any other path, and a wrapper without such an escript, is returned as is.
   */
  @NotNull
  public static String getRebarEscriptPath(@NotNull String rebarPath) {
    String lowerCasePath = rebarPath.toLowerCase(Locale.ROOT);
    for (String extension : REBAR_WRAPPER_EXTENSIONS) {
      if (lowerCasePath.endsWith(extension)) {
        File escript = new File(rebarPath.substring(0, rebarPath.length() - extension.length()));
        return escript.isFile() ? escript.getPath() : rebarPath;
      }
    }
    return rebarPath;
  }

  /**
   * Whether the rebar path is run with the escript of the Erlang SDK. A script for another interpreter, whose first line
   * is a shebang that does not name escript, such as the sh script that `rebar3 local install` writes, is run directly
   * instead, with {@link #getPathWithSdkFirst} as PATH, so that the erl it runs is the SDK's.
   */
  public static boolean isEscript(@NotNull String rebarPath) {
    try (BufferedReader reader = Files.newBufferedReader(Paths.get(rebarPath), StandardCharsets.ISO_8859_1)) {
      String firstLine = reader.readLine();
      return firstLine == null || !firstLine.startsWith("#!") || firstLine.contains("escript");
    }
    catch (IOException | InvalidPathException e) {
      return true;
    }
  }

  /**
   * The PATH with the bin directory of the Erlang SDK first.
   */
  @NotNull
  public static String getPathWithSdkFirst(@NotNull String sdkHome, @Nullable String path) {
    String sdkBin = JpsErlangSdkType.getByteCodeInterpreterExecutable(sdkHome).getParent();
    return StringUtil.isEmpty(path) ? sdkBin : sdkBin + File.pathSeparator + path;
  }
}
