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
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.vfs.LocalFileSystem;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.LoggedErrorProcessor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import com.intellij.util.ThrowableRunnable;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.io.File;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.regex.Pattern;

@SuppressWarnings("ConstantConditions")
public class FileReferenceFilterTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  public void setUp() throws Exception {
    super.setUp();
    File currentTestRoot = new File("testData/rebar/sampleProject");
    String basePath = getProject().getBasePath();
    assertNotNull(basePath);
    FileUtil.copyDir(currentTestRoot, new File(basePath));
    setUpProjectSdk();
  }

  public void testCompilationErrorRelativePath() {
    FileReferenceFilter compilationErrorFilter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);
    String consoleOutput = "some text||src/a_module.erl:123: more text here";
    Filter.Result result = compilationErrorFilter.applyFilter(consoleOutput, consoleOutput.length());
    List<Filter.ResultItem> resultItems = result.getResultItems();
    Filter.ResultItem item = resultItems.getFirst();
    assertEquals(11, item.getHighlightStartOffset());
    assertEquals(31, item.getHighlightEndOffset());
    assertNotNull(item.getHyperlinkInfo());
  }

  public void testCompilationErrorAbsolutePath() {
    FileReferenceFilter compilationErrorFilter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);
    String consoleOutput = "some text||" + getProject().getBasePath() + "/src/a_module.erl:123: more text here";
    Filter.Result result = compilationErrorFilter.applyFilter(consoleOutput, consoleOutput.length());

    List<Filter.ResultItem> resultItems = result.getResultItems();
    Filter.ResultItem item = resultItems.getFirst();
    assertEquals(11, item.getHighlightStartOffset());
    assertEquals(32 + getProject().getBasePath().length(), item.getHighlightEndOffset());
    assertNotNull(item.getHyperlinkInfo());
  }

  public void testCompilationErrorMissingPath() {
    FileReferenceFilter compilationErrorFilter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);
    String consoleOutput = "some text||src/B_module.erl:123: more text here"; // may be case insensitive
    Filter.Result result = compilationErrorFilter.applyFilter(consoleOutput, consoleOutput.length());
    List<Filter.ResultItem> resultItems = result.getResultItems();
    Filter.ResultItem item = resultItems.getFirst();
    assertEquals(11, item.getHighlightStartOffset());
    assertEquals(31, item.getHighlightEndOffset());
    assertNull(item.getHyperlinkInfo());
  }

  public void testEunitErrorPath() {
    FileReferenceFilter compilationErrorFilter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.EUNIT_ERROR_PATH);
    String consoleOutput = "some text (src/a_module.erl, line 123) more text here";
    Filter.Result result = compilationErrorFilter.applyFilter(consoleOutput, consoleOutput.length());
    List<Filter.ResultItem> resultItems = result.getResultItems();
    Filter.ResultItem item = resultItems.getFirst();
    assertEquals(11, item.getHighlightStartOffset());
    assertEquals(37, item.getHighlightEndOffset());
    assertNotNull(item.getHyperlinkInfo());
  }
  
  public void testEunitFullErrorPath() {
    FileReferenceFilter compilationErrorFilter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.EUNIT_ERROR_PATH);
    File base = new File(getProject().getBasePath());
    File file = ContainerUtil.getFirstItem(FileUtil.findFilesByMask(Pattern.compile(".*\\.erl"), base));
    VirtualFile vFile = LocalFileSystem.getInstance().findFileByIoFile(file);
    assertNotNull(vFile);
    String canonicalPath = vFile.getCanonicalPath();
    String consoleOutput = "in function bisect_server_test:'-false_test/0-fun-0-'/0 (" + canonicalPath + ", line 14)";
    Filter.Result result = compilationErrorFilter.applyFilter(consoleOutput, consoleOutput.length());
    assertNotNull(result.getFirstHyperlinkInfo());
  }

  public void testEunitFailurePath() {
    FileReferenceFilter compilationErrorFilter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.EUNIT_FAILURE_PATH);
    String consoleOutput = "some text [{file,\"src/a_module.erl\"},{line,123}] more text here";
    Filter.Result result = compilationErrorFilter.applyFilter(consoleOutput, consoleOutput.length());
    List<Filter.ResultItem> resultItems = result.getResultItems();
    Filter.ResultItem item = resultItems.getFirst();
    assertEquals(10, item.getHighlightStartOffset());
    assertEquals(48, item.getHighlightEndOffset());
    assertNotNull(item.getHyperlinkInfo());
  }

  public void testMultiplePathsOnSingleLine() {
    FileReferenceFilter filter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.EUNIT_FAILURE_PATH);
    String first = "[{file,\"src/a_module.erl\"},{line,12}]";
    String second = "[{file,\"lists.erl\"},{line,34}]";
    String consoleOutput = "[{a_module,foo,0," + first + "},{lists,map,2," + second + "}]";
    Filter.Result result = filter.applyFilter(consoleOutput, consoleOutput.length());
    assertNotNull(result);
    List<Filter.ResultItem> resultItems = result.getResultItems();
    assertEquals(2, resultItems.size());

    Filter.ResultItem firstItem = resultItems.get(0);
    assertEquals(consoleOutput.indexOf(first), firstItem.getHighlightStartOffset());
    assertEquals(consoleOutput.indexOf(first) + first.length(), firstItem.getHighlightEndOffset());
    assertNotNull(firstItem.getHyperlinkInfo());

    Filter.ResultItem secondItem = resultItems.get(1);
    assertEquals(consoleOutput.indexOf(second), secondItem.getHighlightStartOffset());
    assertEquals(consoleOutput.indexOf(second) + second.length(), secondItem.getHighlightEndOffset());
    assertNotNull(secondItem.getHyperlinkInfo());
  }

  public void testMultipleEunitErrorPathsWithLineOffset() {
    FileReferenceFilter filter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.EUNIT_ERROR_PATH);
    String first = "src/a_module.erl, line 12";
    String second = "lists.erl, line 34";
    String consoleOutput = "in function a_module:foo/0 (" + first + "), in function lists:map/2 (" + second + ")";
    int lineStartOffset = 50;
    Filter.Result result = filter.applyFilter(consoleOutput, lineStartOffset + consoleOutput.length());
    assertNotNull(result);
    List<Filter.ResultItem> resultItems = result.getResultItems();
    assertEquals(2, resultItems.size());

    Filter.ResultItem firstItem = resultItems.get(0);
    assertEquals(lineStartOffset + consoleOutput.indexOf(first), firstItem.getHighlightStartOffset());
    assertEquals(lineStartOffset + consoleOutput.indexOf(first) + first.length(), firstItem.getHighlightEndOffset());
    assertNotNull(firstItem.getHyperlinkInfo());

    Filter.ResultItem secondItem = resultItems.get(1);
    assertEquals(lineStartOffset + consoleOutput.indexOf(second), secondItem.getHighlightStartOffset());
    assertEquals(lineStartOffset + consoleOutput.indexOf(second) + second.length(), secondItem.getHighlightEndOffset());
    assertNotNull(secondItem.getHyperlinkInfo());
  }

  public void testMultipleCompilationErrorPathsMixedMissingAndResolved() {
    FileReferenceFilter filter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);
    String missing = "src/B_module.erl:12";
    String resolved = "src/a_module.erl:34";
    String consoleOutput = "err||" + missing + ": failed||" + resolved + ": ok";
    Filter.Result result = filter.applyFilter(consoleOutput, consoleOutput.length());
    assertNotNull(result);
    List<Filter.ResultItem> resultItems = result.getResultItems();
    assertEquals(2, resultItems.size());

    Filter.ResultItem firstItem = resultItems.get(0);
    assertEquals(consoleOutput.indexOf(missing), firstItem.getHighlightStartOffset());
    assertEquals(consoleOutput.indexOf(missing) + missing.length(), firstItem.getHighlightEndOffset());
    assertNull(firstItem.getHyperlinkInfo());

    Filter.ResultItem secondItem = resultItems.get(1);
    assertEquals(consoleOutput.indexOf(resolved), secondItem.getHighlightStartOffset());
    assertEquals(consoleOutput.indexOf(resolved) + resolved.length(), secondItem.getHighlightEndOffset());
    assertNotNull(secondItem.getHyperlinkInfo());
    assertSame(secondItem.getHyperlinkInfo(), result.getFirstHyperlinkInfo());
  }

  public void testLinkToSdkFile() {
    FileReferenceFilter compilationErrorFilter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);
    String consoleOutput = "some text||src/lists.erl:123: more text here";
    Filter.Result result = compilationErrorFilter.applyFilter(consoleOutput, consoleOutput.length());
    assertNotNull(result.getFirstHyperlinkInfo());
  }

  public void testLinkToSdkFileNoSrc() {
    FileReferenceFilter compilationErrorFilter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);
    String consoleOutput = "some text||lists.erl:123: more text here";
    Filter.Result result = compilationErrorFilter.applyFilter(consoleOutput, consoleOutput.length());
    assertNotNull(result.getFirstHyperlinkInfo());
  }

  public void testWindowsDrivePathAfterText() {
    FileReferenceFilter compilationErrorFilter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);
    String consoleOutput = "error in C:\\work\\a_module.erl:12: more text here";
    Filter.Result result = compilationErrorFilter.applyFilter(consoleOutput, consoleOutput.length());
    Filter.ResultItem item = result.getResultItems().getFirst();
    assertEquals(9, item.getHighlightStartOffset());
    assertEquals(32, item.getHighlightEndOffset());
  }

  // a letter, a colon and digits at the start of a run are a drive letter first, not a one-letter path and a line
  public void testDriveLetterTriedBeforeOneLetterPath() {
    FileReferenceFilter compilationErrorFilter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);
    String consoleOutput = "x:2x:2";
    Filter.ResultItem item = compilationErrorFilter.applyFilter(consoleOutput, consoleOutput.length()).getResultItems().getFirst();
    assertEquals(0, item.getHighlightStartOffset());
    assertEquals(6, item.getHighlightEndOffset());
  }

  // #965: a long run of path characters, such as a hex dump, must not take seconds to filter
  public void testLongLineWithoutPath() {
    String consoleOutput = "deadbeef".repeat(6250);
    for (String expression : List.of(ErlangConsoleUtil.COMPILATION_ERROR_PATH, ErlangConsoleUtil.EUNIT_ERROR_PATH,
                                     ErlangConsoleUtil.EUNIT_FAILURE_PATH)) {
      FileReferenceFilter filter = new FileReferenceFilter(getProject(), expression);
      long start = System.nanoTime();
      assertNull(filter.applyFilter(consoleOutput, consoleOutput.length()));
      long millis = (System.nanoTime() - start) / 1_000_000;
      assertTrue(expression + " took " + millis + " ms", millis < 2000);
    }
  }

  public void testLongBogusSecondMatch() throws Throwable {
    FileReferenceFilter filter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);
    String consoleOutput = "src/a_module.erl:12||" + "a".repeat(50_000) + ":1";
    List<String> warnings = Collections.synchronizedList(new ArrayList<>());
    Filter.Result[] resultHolder = new Filter.Result[1];
    long[] millisHolder = new long[1];
    LoggedErrorProcessor.executeWith(new LoggedErrorProcessor() {
      @Override
      public boolean processWarn(@NotNull String category, @NotNull String message, @Nullable Throwable t) {
        warnings.add(category + ": " + message);
        return false;
      }
    }, (ThrowableRunnable<Throwable>)() -> {
      long start = System.nanoTime();
      resultHolder[0] = filter.applyFilter(consoleOutput, consoleOutput.length());
      millisHolder[0] = (System.nanoTime() - start) / 1_000_000;
    });
    assertTrue("filtering long bogus second match took " + millisHolder[0] + " ms", millisHolder[0] < 2000);
    assertEmpty(warnings);
    Filter.Result result = resultHolder[0];
    assertNotNull(result);
    List<Filter.ResultItem> resultItems = result.getResultItems();
    assertEquals(2, resultItems.size());
    assertNotNull(resultItems.get(0).getHyperlinkInfo());
    assertNull(resultItems.get(1).getHyperlinkInfo());
  }

  public void testLongDirectoryComponentFallsBackToFilename() throws Throwable {
    FileReferenceFilter filter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);
    String consoleOutput = "src/a_module.erl:12||" + "a".repeat(500) + "/lists.erl:34||" + "a".repeat(300) + ".erl:56";
    List<String> warnings = Collections.synchronizedList(new ArrayList<>());
    Filter.Result[] resultHolder = new Filter.Result[1];
    LoggedErrorProcessor.executeWith(new LoggedErrorProcessor() {
      @Override
      public boolean processWarn(@NotNull String category, @NotNull String message, @Nullable Throwable t) {
        warnings.add(category + ": " + message);
        return false;
      }
    }, (ThrowableRunnable<Throwable>)() -> resultHolder[0] = filter.applyFilter(consoleOutput, consoleOutput.length()));
    assertEmpty(warnings);
    Filter.Result result = resultHolder[0];
    assertNotNull(result);
    List<Filter.ResultItem> resultItems = result.getResultItems();
    assertEquals(3, resultItems.size());
    assertNotNull(resultItems.get(0).getHyperlinkInfo());
    assertNotNull(resultItems.get(1).getHyperlinkInfo());
    assertNull(resultItems.get(2).getHyperlinkInfo());
  }

  @NotNull
  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return new DefaultLightProjectDescriptor() {
      @Override
      public Sdk getSdk() {
        return ErlangSdkType.createMockSdk("testData/mockSdk-R15B02/", ErlangSdkRelease.V_R15B02);
      }
    };
  }
}
