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

import com.intellij.execution.filters.Filter;
import com.intellij.execution.filters.HyperlinkInfo;
import com.intellij.execution.filters.InvalidExpressionException;
import com.intellij.execution.filters.OpenFileHyperlinkInfo;
import com.intellij.openapi.progress.ProgressManager;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.openapi.vfs.LocalFileSystem;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.search.FilenameIndex;
import com.intellij.psi.search.GlobalSearchScope;
import com.intellij.psi.search.ProjectScope;
import org.jetbrains.annotations.NonNls;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.io.File;
import java.util.ArrayList;
import java.util.List;
import java.util.TreeMap;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

public final class FileReferenceFilter implements Filter {
  public static final String PATH_MACROS = "$FILE_PATH$";
  public static final String LINE_MACROS = "$LINE$";
  private static final String COLUMN_MACROS = "$COLUMN$";

  private static final String PATH_CHARS = "[0-9 a-z_A-Z\\-\\\\./]";
  // A path starts at a drive letter or at the beginning of a run of path characters, tried in that order. Retrying
  // the match from every character of a long run made filtering quadratic in the length of the line.
  private static final String FILE_PATH_REGEXP = "((?:\\p{Alpha}\\:|(?<!" + PATH_CHARS + "))" + PATH_CHARS + "+)";
  private static final String NUMBER_REGEXP = "([0-9]+)";
  private static final int MAX_PATH_COMPONENT_LENGTH = 255;
  private static final int MAX_PATH_LENGTH = 4095;

  private final Pattern myPattern;
  private final Project myProject;
  private final int myFileMatchGroup;
  private final int myLineMatchGroup;
  private final int myColumnMatchGroup;

  public FileReferenceFilter(@NotNull Project project, @NonNls @NotNull String expression) {
    myProject = project;
    if (StringUtil.isEmpty(expression)) {
      throw new InvalidExpressionException("expression is empty");
    }
    int filePathIndex = expression.indexOf(PATH_MACROS);
    int lineIndex = expression.indexOf(LINE_MACROS);
    int columnIndex = expression.indexOf(COLUMN_MACROS);

    if (filePathIndex == -1) {
      throw new InvalidExpressionException("Expression must contain " + PATH_MACROS + " macros.");
    }
    TreeMap<Integer,String> map = new TreeMap<>();
    map.put(filePathIndex, PATH_MACROS);
    expression = StringUtil.replace(expression, PATH_MACROS, FILE_PATH_REGEXP);

    if (lineIndex != -1) {
      expression = StringUtil.replace(expression, LINE_MACROS, NUMBER_REGEXP);
      map.put(lineIndex, LINE_MACROS);
    }

    if (columnIndex != -1) {
      expression = StringUtil.replace(expression, COLUMN_MACROS, NUMBER_REGEXP);
      map.put(columnIndex, COLUMN_MACROS);
    }

    // The block below determines the registers based on the sorted map.
    int count = 0;
    for (Integer integer : map.keySet()) {
      count++;
      String s = map.get(integer);

      if (PATH_MACROS.equals(s)) {
        filePathIndex = count;
      }
      else if (LINE_MACROS.equals(s)) {
        lineIndex = count;
      }
      else if (COLUMN_MACROS.equals(s)) {
        columnIndex = count;
      }
    }

    myFileMatchGroup = filePathIndex;
    myLineMatchGroup = lineIndex;
    myColumnMatchGroup = columnIndex;
    myPattern = Pattern.compile(expression, Pattern.MULTILINE);
  }

  @Nullable
  public Result applyFilter(@NotNull String line, int entireLength) {
    Matcher matcher = myPattern.matcher(line);
    List<ResultItem> items = null;
    int lineStartOffset = entireLength - line.length();
    while (matcher.find()) {
      ProgressManager.checkCanceled();
      String filePath = matcher.group(myFileMatchGroup);
      int fileLine = matchGroupToNumber(matcher, myLineMatchGroup);
      int fileCol = matchGroupToNumber(matcher, myColumnMatchGroup);
      int highlightStartOffset = lineStartOffset + matcher.start(0);
      int highlightEndOffset = lineStartOffset + matcher.end(0);
      VirtualFile absolutePath = resolveAbsolutePath(filePath);
      HyperlinkInfo hyperLink = absolutePath != null
        ? new OpenFileHyperlinkInfo(myProject, absolutePath, fileLine, fileCol) : null;
      if (items == null) {
        items = new ArrayList<>();
      }
      items.add(new ResultItem(highlightStartOffset, highlightEndOffset, hyperLink));
    }
    return items != null ? new Result(items) : null;
  }

  private static int matchGroupToNumber(@NotNull Matcher matcher, int matchGroup) {
    int number = 0;
    if (matchGroup != -1) {
      try {
        number = Integer.parseInt(matcher.group(matchGroup));
      } catch (NumberFormatException e) { // Ignore
      }
    }
    return number > 0 ? number - 1 : 0;
  }

  @Nullable
  private VirtualFile resolveAbsolutePath(@NotNull String path) {
    VirtualFile asIsFile = pathToVirtualFile(path);
    if (asIsFile != null) {
      return asIsFile;
    }
    String projectBasePath = myProject.getBasePath();
    if (projectBasePath != null) {
      String projectBasedPath = path.startsWith(projectBasePath) ? path : new File(projectBasePath, path).getAbsolutePath();
      VirtualFile projectBasedFile = pathToVirtualFile(projectBasedPath);
      if (projectBasedFile != null) {
        return projectBasedFile;
      }
    }
    if (path.endsWith(".erl")) {
      int lastSeparator = Math.max(path.lastIndexOf('/'), path.lastIndexOf('\\'));
      String filename = lastSeparator >= 0 ? path.substring(lastSeparator + 1) : path;
      if (filename.length() <= MAX_PATH_COMPONENT_LENGTH) {
        GlobalSearchScope projectScope = ProjectScope.getProjectScope(myProject);
        var projectFiles = FilenameIndex.getVirtualFilesByName(filename, projectScope);
        if (!projectFiles.isEmpty()) {
          return projectFiles.iterator().next();
        }
        GlobalSearchScope libraryScope = ProjectScope.getLibrariesScope(myProject);
        var libraryFiles = FilenameIndex.getVirtualFilesByName(filename, libraryScope);
        if (!libraryFiles.isEmpty()) {
          return libraryFiles.iterator().next();
        }
      }
    }
    return null;
  }

  @Nullable
  private static VirtualFile pathToVirtualFile(@NotNull String path) {
    String normalizedPath = path.replace(File.separatorChar, '/');
    if (!isLookupablePath(normalizedPath)) {
      return null;
    }
    return LocalFileSystem.getInstance().findFileByPath(normalizedPath);
  }

  private static boolean isLookupablePath(@NotNull String normalizedPath) {
    int length = normalizedPath.length();
    if (length > MAX_PATH_LENGTH) {
      return false;
    }
    int segmentStart = 0;
    for (int i = 0; i < length; i++) {
      if (normalizedPath.charAt(i) == '/') {
        if (i - segmentStart > MAX_PATH_COMPONENT_LENGTH) {
          return false;
        }
        segmentStart = i + 1;
      }
    }
    return length - segmentStart <= MAX_PATH_COMPONENT_LENGTH;
  }
}
