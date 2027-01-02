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
import com.intellij.execution.filters.OpenFileHyperlinkInfo;
import com.intellij.openapi.fileEditor.OpenFileDescriptor;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.vfs.LocalFileSystem;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;

import java.io.File;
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

  public void testCompilationErrorRelativePathAfterTextAndSpace() {
    FileReferenceFilter compilationErrorFilter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);
    String consoleOutput = "foo:bar(1) src/a_module.erl:12";
    Filter.Result result = compilationErrorFilter.applyFilter(consoleOutput, consoleOutput.length());
    assertNotNull(result);
    List<Filter.ResultItem> resultItems = result.getResultItems();
    Filter.ResultItem item = resultItems.getFirst();
    assertEquals(11, item.getHighlightStartOffset());
    assertEquals(30, item.getHighlightEndOffset());
    assertNotNull(item.getHyperlinkInfo());
  }

  public void testCompilationErrorRelativePathDisambiguatesDirectoryAfterTextAndSpace() throws Exception {
    File otherDir = new File(getProject().getBasePath(), "other");
    File otherFile = new File(otherDir, "a_module.erl");
    try {
      FileUtil.writeToFile(otherFile, "-module(a_module).\n");
      VirtualFile otherVFile = LocalFileSystem.getInstance().refreshAndFindFileByIoFile(otherFile);
      VirtualFile srcVFile = LocalFileSystem.getInstance().refreshAndFindFileByIoFile(new File(getProject().getBasePath(), "src/a_module.erl"));
      assertNotNull(otherVFile);
      assertNotNull(srcVFile);

      FileReferenceFilter filter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);

      String srcOutput = "foo:bar(1) src/a_module.erl:12";
      Filter.ResultItem srcItem = filter.applyFilter(srcOutput, srcOutput.length()).getResultItems().getFirst();
      assertEquals(11, srcItem.getHighlightStartOffset());
      assertEquals(30, srcItem.getHighlightEndOffset());
      assertEquals(srcVFile, getHyperlinkFile(srcItem));

      String otherOutput = "foo:bar(1) other/a_module.erl:12";
      Filter.ResultItem otherItem = filter.applyFilter(otherOutput, otherOutput.length()).getResultItems().getFirst();
      assertEquals(11, otherItem.getHighlightStartOffset());
      assertEquals(32, otherItem.getHighlightEndOffset());
      assertEquals(otherVFile, getHyperlinkFile(otherItem));

      String proseSrcOutput = "error in src/a_module.erl:12";
      Filter.ResultItem proseSrcItem = filter.applyFilter(proseSrcOutput, proseSrcOutput.length()).getResultItems().getFirst();
      assertEquals(9, proseSrcItem.getHighlightStartOffset());
      assertEquals(28, proseSrcItem.getHighlightEndOffset());
      assertEquals(srcVFile, getHyperlinkFile(proseSrcItem));

      String proseOtherOutput = "error in other/a_module.erl:12";
      Filter.ResultItem proseOtherItem = filter.applyFilter(proseOtherOutput, proseOtherOutput.length()).getResultItems().getFirst();
      assertEquals(9, proseOtherItem.getHighlightStartOffset());
      assertEquals(30, proseOtherItem.getHighlightEndOffset());
      assertEquals(otherVFile, getHyperlinkFile(proseOtherItem));
    }
    finally {
      FileUtil.delete(otherDir);
      LocalFileSystem.getInstance().refreshIoFiles(List.of(otherDir));
    }
  }

  public void testPathWithInternalSpaces() throws Exception {
    File spaceDir = new File(getProject().getBasePath(), "my dir");
    File spaceFile = new File(spaceDir, "space_module.erl");
    try {
      FileUtil.writeToFile(spaceFile, "-module(space_module).\n");
      VirtualFile spaceVFile = LocalFileSystem.getInstance().refreshAndFindFileByIoFile(spaceFile);
      assertNotNull(spaceVFile);

      FileReferenceFilter compilationFilter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);
      String afterPunct = "foo:bar(1) my dir/space_module.erl:12";
      Filter.ResultItem afterPunctItem = compilationFilter.applyFilter(afterPunct, afterPunct.length()).getResultItems().getFirst();
      assertEquals(11, afterPunctItem.getHighlightStartOffset());
      assertEquals(37, afterPunctItem.getHighlightEndOffset());
      assertEquals(spaceVFile, getHyperlinkFile(afterPunctItem));

      String afterProse = "error in my dir/space_module.erl:12";
      Filter.ResultItem afterProseItem = compilationFilter.applyFilter(afterProse, afterProse.length()).getResultItems().getFirst();
      assertEquals(9, afterProseItem.getHighlightStartOffset());
      assertEquals(35, afterProseItem.getHighlightEndOffset());
      assertEquals(spaceVFile, getHyperlinkFile(afterProseItem));

      FileReferenceFilter eunitErrorFilter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.EUNIT_ERROR_PATH);
      String eunitErrorOutput = "error in my dir/space_module.erl, line 12";
      Filter.ResultItem eunitErrorItem = eunitErrorFilter.applyFilter(eunitErrorOutput, eunitErrorOutput.length()).getResultItems().getFirst();
      assertEquals(9, eunitErrorItem.getHighlightStartOffset());
      assertEquals(41, eunitErrorItem.getHighlightEndOffset());
      assertEquals(spaceVFile, getHyperlinkFile(eunitErrorItem));

      FileReferenceFilter eunitFailureFilter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.EUNIT_FAILURE_PATH);
      String eunitFailureOutput = "some text [{file,\"my dir/space_module.erl\"},{line,12}] more text";
      Filter.ResultItem eunitFailureItem = eunitFailureFilter.applyFilter(eunitFailureOutput, eunitFailureOutput.length()).getResultItems().getFirst();
      assertEquals(10, eunitFailureItem.getHighlightStartOffset());
      assertEquals(54, eunitFailureItem.getHighlightEndOffset());
      assertEquals(spaceVFile, getHyperlinkFile(eunitFailureItem));
    }
    finally {
      FileUtil.delete(spaceDir);
      LocalFileSystem.getInstance().refreshIoFiles(List.of(spaceDir));
    }
  }

  public void testEunitErrorPathAfterTextAndSpace() {
    FileReferenceFilter eunitErrorFilter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.EUNIT_ERROR_PATH);
    String afterPunct = "foo:bar(1) src/a_module.erl, line 12";
    Filter.ResultItem afterPunctItem = eunitErrorFilter.applyFilter(afterPunct, afterPunct.length()).getResultItems().getFirst();
    assertEquals(11, afterPunctItem.getHighlightStartOffset());
    assertEquals(36, afterPunctItem.getHighlightEndOffset());
    assertNotNull(afterPunctItem.getHyperlinkInfo());

    String afterProse = "error in src/a_module.erl, line 12";
    Filter.ResultItem afterProseItem = eunitErrorFilter.applyFilter(afterProse, afterProse.length()).getResultItems().getFirst();
    assertEquals(9, afterProseItem.getHighlightStartOffset());
    assertEquals(34, afterProseItem.getHighlightEndOffset());
    assertNotNull(afterProseItem.getHyperlinkInfo());
  }

  public void testSpacesOnlyBeforeColonSkipped() {
    FileReferenceFilter filter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);
    String consoleOutput = "foo:   :12 src/a_module.erl:12";
    Filter.ResultItem item = filter.applyFilter(consoleOutput, consoleOutput.length()).getResultItems().getFirst();
    assertEquals(11, item.getHighlightStartOffset());
    assertEquals(30, item.getHighlightEndOffset());
    assertNotNull(item.getHyperlinkInfo());
  }

  public void testMissingPathWithSpaceInBasenamePreservesBasename() throws Exception {
    VirtualFile indexedFile = myFixture.addFileToProject("src/my module.erl", "-module(my_module).\n").getVirtualFile();
    File rootFile = new File(getProject().getBasePath(), "module.erl");
    try {
      FileUtil.writeToFile(rootFile, "-module(module).\n");
      VirtualFile rootVFile = LocalFileSystem.getInstance().refreshAndFindFileByIoFile(rootFile);
      assertNotNull(rootVFile);

      FileReferenceFilter filter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);

      String directOutput = "build/my module.erl:12";
      Filter.ResultItem directItem = filter.applyFilter(directOutput, directOutput.length()).getResultItems().getFirst();
      assertEquals(0, directItem.getHighlightStartOffset());
      assertEquals(22, directItem.getHighlightEndOffset());
      assertEquals(indexedFile, getHyperlinkFile(directItem));

      String proseOutput = "error in build/my module.erl:12";
      Filter.ResultItem proseItem = filter.applyFilter(proseOutput, proseOutput.length()).getResultItems().getFirst();
      assertEquals(indexedFile, getHyperlinkFile(proseItem));
    }
    finally {
      FileUtil.delete(rootFile);
      LocalFileSystem.getInstance().refreshIoFiles(List.of(rootFile));
    }
  }

  public void testEunitFailurePathPreservesLeadingSpace() throws Exception {
    File leadingSpaceDir = new File(getProject().getBasePath(), " src");
    File leadingSpaceFile = new File(leadingSpaceDir, "a_module.erl");
    try {
      FileUtil.writeToFile(leadingSpaceFile, "-module(a_module).\n");
      VirtualFile leadingSpaceVFile = LocalFileSystem.getInstance().refreshAndFindFileByIoFile(leadingSpaceFile);
      assertNotNull(leadingSpaceVFile);

      FileReferenceFilter filter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.EUNIT_FAILURE_PATH);
      String consoleOutput = "some text [{file,\" src/a_module.erl\"},{line,12}] more text";
      Filter.ResultItem item = filter.applyFilter(consoleOutput, consoleOutput.length()).getResultItems().getFirst();
      assertEquals(10, item.getHighlightStartOffset());
      assertEquals(48, item.getHighlightEndOffset());
      assertEquals(leadingSpaceVFile, getHyperlinkFile(item));
    }
    finally {
      FileUtil.delete(leadingSpaceDir);
      LocalFileSystem.getInstance().refreshIoFiles(List.of(leadingSpaceDir));
    }
  }

  public void testSeparatorFreePathWithSpaceInBasenamePreservesBasename() throws Exception {
    VirtualFile indexedFile = myFixture.addFileToProject("src/my module.erl", "-module(my_module).\n").getVirtualFile();
    File rootFile = new File(getProject().getBasePath(), "module.erl");
    try {
      FileUtil.writeToFile(rootFile, "-module(module).\n");
      VirtualFile rootVFile = LocalFileSystem.getInstance().refreshAndFindFileByIoFile(rootFile);
      assertNotNull(rootVFile);

      FileReferenceFilter filter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);

      String directOutput = "my module.erl:12";
      Filter.ResultItem directItem = filter.applyFilter(directOutput, directOutput.length()).getResultItems().getFirst();
      assertEquals(0, directItem.getHighlightStartOffset());
      assertEquals(16, directItem.getHighlightEndOffset());
      assertEquals(indexedFile, getHyperlinkFile(directItem));

      String proseOutput = "error in my module.erl:12";
      Filter.ResultItem proseItem = filter.applyFilter(proseOutput, proseOutput.length()).getResultItems().getFirst();
      assertEquals(9, proseItem.getHighlightStartOffset());
      assertEquals(25, proseItem.getHighlightEndOffset());
      assertEquals(indexedFile, getHyperlinkFile(proseItem));

      String afterPunctOutput = "foo:bar(1) my module.erl:12";
      Filter.ResultItem afterPunctItem = filter.applyFilter(afterPunctOutput, afterPunctOutput.length()).getResultItems().getFirst();
      assertEquals(11, afterPunctItem.getHighlightStartOffset());
      assertEquals(27, afterPunctItem.getHighlightEndOffset());
      assertEquals(indexedFile, getHyperlinkFile(afterPunctItem));
    }
    finally {
      FileUtil.delete(rootFile);
      LocalFileSystem.getInstance().refreshIoFiles(List.of(rootFile));
    }
  }

  public void testCompilationErrorLeadingSpaceDirectoryPreservedAtLineStart() throws Exception {
    File leadingSpaceDir = new File(getProject().getBasePath(), " src");
    File leadingSpaceFile = new File(leadingSpaceDir, "a_module.erl");
    try {
      FileUtil.writeToFile(leadingSpaceFile, "-module(a_module).\n");
      VirtualFile leadingSpaceVFile = LocalFileSystem.getInstance().refreshAndFindFileByIoFile(leadingSpaceFile);
      VirtualFile srcVFile = LocalFileSystem.getInstance().refreshAndFindFileByIoFile(new File(getProject().getBasePath(), "src/a_module.erl"));
      assertNotNull(leadingSpaceVFile);
      assertNotNull(srcVFile);

      FileReferenceFilter filter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);

      String lineStartOutput = " src/a_module.erl:12";
      Filter.ResultItem lineStartItem = filter.applyFilter(lineStartOutput, lineStartOutput.length()).getResultItems().getFirst();
      assertEquals(0, lineStartItem.getHighlightStartOffset());
      assertEquals(20, lineStartItem.getHighlightEndOffset());
      assertEquals(leadingSpaceVFile, getHyperlinkFile(lineStartItem));

      String afterTextOutput = "foo:bar(1) src/a_module.erl:12";
      Filter.ResultItem afterTextItem = filter.applyFilter(afterTextOutput, afterTextOutput.length()).getResultItems().getFirst();
      assertEquals(11, afterTextItem.getHighlightStartOffset());
      assertEquals(30, afterTextItem.getHighlightEndOffset());
      assertEquals(srcVFile, getHyperlinkFile(afterTextItem));
    }
    finally {
      FileUtil.delete(leadingSpaceDir);
      LocalFileSystem.getInstance().refreshIoFiles(List.of(leadingSpaceDir));
    }
  }

  private static VirtualFile getHyperlinkFile(@NotNull Filter.ResultItem item) {
    assertInstanceOf(item.getHyperlinkInfo(), OpenFileHyperlinkInfo.class);
    OpenFileDescriptor descriptor = ((OpenFileHyperlinkInfo) item.getHyperlinkInfo()).getDescriptor();
    assertNotNull(descriptor);
    return descriptor.getFile();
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
    List<String> lines = List.of("deadbeef".repeat(6250), "dead beef ".repeat(5000), " ".repeat(50000));
    for (String consoleOutput : lines) {
      for (String expression : List.of(ErlangConsoleUtil.COMPILATION_ERROR_PATH, ErlangConsoleUtil.EUNIT_ERROR_PATH,
                                       ErlangConsoleUtil.EUNIT_FAILURE_PATH)) {
        FileReferenceFilter filter = new FileReferenceFilter(getProject(), expression);
        long start = System.nanoTime();
        assertNull(filter.applyFilter(consoleOutput, consoleOutput.length()));
        long millis = (System.nanoTime() - start) / 1_000_000;
        assertTrue(expression + " took " + millis + " ms", millis < 2000);
      }
    }
  }

  public void testLongLineWithManySpacesBeforeMissingPath() {
    String consoleOutput = "word ".repeat(5000) + "src/missing.erl:12";
    FileReferenceFilter filter = new FileReferenceFilter(getProject(), ErlangConsoleUtil.COMPILATION_ERROR_PATH);
    long start = System.nanoTime();
    Filter.Result result = filter.applyFilter(consoleOutput, consoleOutput.length());
    long millis = (System.nanoTime() - start) / 1_000_000;
    assertNotNull(result);
    assertNull(result.getFirstHyperlinkInfo());
    assertTrue("filtering took " + millis + " ms", millis < 2000);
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
