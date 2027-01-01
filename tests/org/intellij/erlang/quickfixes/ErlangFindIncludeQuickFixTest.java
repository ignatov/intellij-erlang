/*
 * Copyright 2012-2015 Sergey Ignatov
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

package org.intellij.erlang.quickfixes;

import com.intellij.codeInsight.intention.preview.IntentionPreviewInfo;
import com.intellij.codeInspection.InspectionManager;
import com.intellij.codeInspection.ProblemDescriptor;
import com.intellij.codeInspection.ProblemHighlightType;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.application.WriteAction;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.fileEditor.FileEditorManager;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.ui.popup.ListPopup;
import com.intellij.openapi.ui.popup.ListPopupStep;
import com.intellij.openapi.util.Ref;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.openapi.vfs.VirtualFileManager;
import com.intellij.openapi.vfs.WritingAccessProvider;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.testFramework.EdtTestUtil;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import com.intellij.testFramework.PlatformTestUtil;
import com.intellij.testFramework.PsiTestUtil;
import com.intellij.testFramework.VfsTestUtil;
import com.intellij.util.concurrency.ThreadingAssertions;
import com.intellij.util.containers.ContainerUtil;
import com.intellij.ui.UiInterceptors;
import org.intellij.erlang.facet.ErlangFacet;
import org.intellij.erlang.icons.ErlangIcons;
import org.intellij.erlang.inspection.ErlangUnresolvedIncludeInspection;
import org.intellij.erlang.inspection.ErlangUnresolvedIncludeLibInspection;
import org.intellij.erlang.psi.ErlangIncludeString;
import org.intellij.erlang.roots.ErlangIncludeDirectoryUtil;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;

import javax.swing.*;
import java.io.IOException;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.List;

public class ErlangFindIncludeQuickFixTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final String TEST_ERL = "-module(test).\n\n-include(\"inc.hrl\").\n";
  private static final String INC_HRL = "% dummy header file\n";

  @Override
  protected boolean runInDispatchThread() {
    return !"testOnChosenWithoutReadLock".equals(getName());
  }

  @Override
  protected String getTestDataPath() {
    return "testData/quickfixes/find_include/" + getTestName(true) + "/";
  }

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
    //noinspection unchecked
    myFixture.enableInspections(ErlangUnresolvedIncludeInspection.class, ErlangUnresolvedIncludeLibInspection.class);
    WriteAction.runAndWait(() -> ErlangFacet.createFacet(myFixture.getModule()));
  }

  public void testSimple() {
    doIncludeTest("inc", "test.erl", "inc/inc.hrl");
  }

  public void testIncludeWithPath() {
    doIncludeTest("hdr", "test.erl", "hdr/inc.hrl");
    myFixture.checkResultByFile("test-after.erl");
  }

  public void testIncludeLibWithPath() {
    doNothingOfferedTest("test.erl", "hdr/inc.hrl");
  }

  public void testIncludeLibWithMatchingPath() {
    doIncludeTest("libs", "test.erl", "libs/app/include/inc.hrl");
    myFixture.checkResultByFile("test-after.erl");
  }

  public void testHeaderOutsideModule() {
    doNothingOfferedTest("test.erl");
  }

  public void testPopupStep() {
    ListPopupStep<Object> step = launchFindIncludeStep("test.erl", "inc/inc.hrl");
    Object item = assertOneElement(step.getValues());
    assertEquals("inc/inc.hrl", step.getTextFor(item));
    assertSame(ErlangIcons.HEADER, step.getIconFor(item));
    assertEquals("Files to Include", step.getTitle());
    assertTrue(step.isSelectable(item));
    assertNull(step.getSeparatorAbove(item));
    assertEquals(0, step.getDefaultOptionIndex());
    assertFalse(step.hasSubstep(item));
    assertFalse(step.isMnemonicsNavigationEnabled());
    assertNull(step.getMnemonicNavigationFilter());
    assertFalse(step.isSpeedSearchEnabled());
    assertNull(step.getSpeedSearchFilter());
    assertFalse(step.isAutoSelectionEnabled());
    assertNull(step.getFinalRunnable());
    step.canceled();
    assertEmpty(ErlangIncludeDirectoryUtil.getIncludeDirectories(myFixture.getModule()));
    myFixture.checkResultByFile("test.erl");
  }

  public void testIncludedErlFile() {
    ListPopupStep<Object> step = launchFindIncludeStep("test.erl", "inc/defs.erl");
    Object item = assertOneElement(step.getValues());
    assertEquals("inc/defs.erl", step.getTextFor(item));
    assertSame(ErlangIcons.FILE, step.getIconFor(item));
    step.onChosen(item, true);
    VirtualFile includeDirectory = assertOneElement(ErlangIncludeDirectoryUtil.getIncludeDirectories(myFixture.getModule()));
    assertTrue(includeDirectory.getPath(), includeDirectory.getPath().endsWith("/inc"));
    myFixture.checkResultByFile("test.erl");
  }

  public void testTwoHeaders() {
    List<String> offered = launchFindInclude("test.erl", "b/inc.hrl", "a/inc.hrl");
    assertEquals(List.of("a/inc.hrl", "b/inc.hrl"), offered);
    VirtualFile includeDirectory = assertOneElement(ErlangIncludeDirectoryUtil.getIncludeDirectories(myFixture.getModule()));
    assertTrue(includeDirectory.getPath(), includeDirectory.getPath().endsWith("/a"));
  }

  public void testDirectoryNamedLikeHeader() throws IOException {
    myFixture.getTempDirFixture().findOrCreateDir("inc/inc.hrl");
    doNothingOfferedTest("test.erl");
  }

  public void testIncludeLibOutsideContent() {
    doNothingOfferedTest("test.erl", "inc.hrl");
  }

  public void testHeaderOutsideProjectDirectory() throws IOException {
    myFixture.configureByText("test.erl", TEST_ERL.replace("inc.hrl", "inc.hrl<caret>"));
    VirtualFile tempRoot = VirtualFileManager.getInstance().findFileByUrl("temp:///");
    assertNotNull(tempRoot);
    VirtualFile outside = VfsTestUtil.createDir(tempRoot, "outsideProjectDir");
    try {
      VfsTestUtil.createFile(outside, "inc/inc.hrl", INC_HRL);
      PsiTestUtil.addContentRoot(myFixture.getModule(), outside);
      try {
        ListPopupStep<Object> step = launchStep();
        Object item = assertOneElement(step.getValues());
        assertEquals("/outsideProjectDir/inc/inc.hrl", step.getTextFor(item));
      }
      finally {
        PsiTestUtil.removeContentEntry(myFixture.getModule(), outside);
      }
    }
    finally {
      WriteAction.runAndWait(() -> outside.delete(this));
    }
  }

  public void testHeaderDeletedBeforeChoice() throws IOException {
    ListPopupStep<Object> step = launchFindIncludeStep("test.erl", "inc/inc.hrl");
    Object item = assertOneElement(step.getValues());
    VirtualFile header = myFixture.findFileInTempDir("inc/inc.hrl");
    WriteAction.runAndWait(() -> header.delete(this));
    step.onChosen(item, true);
    assertEmpty(ErlangIncludeDirectoryUtil.getIncludeDirectories(myFixture.getModule()));
    myFixture.checkResultByFile("test.erl");
  }

  public void testEditorClosedBeforePopup() {
    myFixture.configureByFiles("test.erl", "inc/inc.hrl");
    ProblemDescriptor descriptor = createDescriptor(myFixture.getFile());
    List<String> offered = interceptPopups();
    VirtualFile test = myFixture.getFile().getVirtualFile();
    ApplicationManager.getApplication().invokeLater(() -> FileEditorManager.getInstance(getProject()).closeFile(test));
    new ErlangFindIncludeQuickFix(true).applyFix(getProject(), descriptor);
    PlatformTestUtil.dispatchAllEventsInIdeEventQueue();
    assertEmpty(offered);
    assertEmpty(ErlangIncludeDirectoryUtil.getIncludeDirectories(myFixture.getModule()));
  }

  public void testNoEditor() {
    myFixture.addFileToProject("inc/inc.hrl", INC_HRL);
    PsiFile file = myFixture.addFileToProject("test.erl", TEST_ERL);
    assertNothingHappens(createDescriptor(file));
  }

  public void testNoModule() throws IOException {
    VirtualFile tempRoot = VirtualFileManager.getInstance().findFileByUrl("temp:///");
    assertNotNull(tempRoot);
    VirtualFile outside = VfsTestUtil.createDir(tempRoot, "outsideModule");
    try {
      VfsTestUtil.createFile(outside, "inc/inc.hrl", INC_HRL);
      VirtualFile test = VfsTestUtil.createFile(outside, "test.erl", TEST_ERL);
      myFixture.openFileInEditor(test);
      assertNothingHappens(createDescriptor(myFixture.getFile()));
    }
    finally {
      WriteAction.runAndWait(() -> outside.delete(this));
    }
  }

  public void testElementDeleted() {
    myFixture.addFileToProject("inc/inc.hrl", INC_HRL);
    myFixture.configureByText("test.erl", TEST_ERL);
    ProblemDescriptor descriptor = createDescriptor(myFixture.getFile());
    PsiElement include = descriptor.getPsiElement().getParent();
    WriteCommandAction.runWriteCommandAction(getProject(), include::delete);
    assertNull(descriptor.getPsiElement());
    assertNothingHappens(descriptor);
  }

  public void testPreview() {
    myFixture.addFileToProject("inc/inc.hrl", INC_HRL);
    myFixture.configureByText("test.erl", TEST_ERL);
    ProblemDescriptor descriptor = createDescriptor(myFixture.getFile());
    assertSame(IntentionPreviewInfo.EMPTY, new ErlangFindIncludeQuickFix(true).generatePreview(getProject(), descriptor));
    assertSame(IntentionPreviewInfo.EMPTY, new ErlangFindIncludeQuickFix(false).generatePreview(getProject(), descriptor));
  }

  public void testOnChosenWithoutReadLock() throws Exception {
    WritingAccessProvider.EP.getPoint(getProject()).registerExtension(new WritingAccessProvider() {
      @Override
      public @NotNull Collection<VirtualFile> requestWriting(@NotNull Collection<? extends VirtualFile> files) {
        ThreadingAssertions.softAssertReadAccess();
        return Collections.emptyList();
      }
    }, getTestRootDisposable());
    ListPopupStep<Object> step = EdtTestUtil.runInEdtAndGet(() -> {
      myFixture.addFileToProject("inc/inc.hrl", INC_HRL);
      myFixture.configureByText("test.erl", TEST_ERL.replace("inc.hrl", "inc.hrl<caret>"));
      return launchStep();
    });
    Object item = assertOneElement(step.getValues());
    SwingUtilities.invokeAndWait(() -> {
      assertFalse("expected EDT without read lock", ApplicationManager.getApplication().isReadAccessAllowed());
      step.onChosen(item, true);
      Runnable finalRunnable = step.getFinalRunnable();
      if (finalRunnable != null) finalRunnable.run();
    });
    VirtualFile includeDirectory = EdtTestUtil.runInEdtAndGet(() ->
      assertOneElement(ErlangIncludeDirectoryUtil.getIncludeDirectories(myFixture.getModule())));
    assertTrue(includeDirectory.getPath(), includeDirectory.getPath().endsWith("/inc"));
  }

  private ProblemDescriptor createDescriptor(PsiFile file) {
    ErlangIncludeString includeString = PsiTreeUtil.findChildOfType(file, ErlangIncludeString.class);
    assertNotNull(includeString);
    return InspectionManager.getInstance(getProject()).createProblemDescriptor(
      includeString, "Unresolved include: file not found", new ErlangFindIncludeQuickFix(true),
      ProblemHighlightType.GENERIC_ERROR_OR_WARNING, true);
  }

  private void assertNothingHappens(ProblemDescriptor descriptor) {
    List<String> offered = interceptPopups();
    new ErlangFindIncludeQuickFix(true).applyFix(getProject(), descriptor);
    PlatformTestUtil.dispatchAllEventsInIdeEventQueue();
    assertEmpty(offered);
    assertEmpty(ErlangIncludeDirectoryUtil.getIncludeDirectories(myFixture.getModule()));
  }

  private List<String> interceptPopups() {
    List<String> offered = new ArrayList<>();
    UiInterceptors.registerPossible(getTestRootDisposable(), new UiInterceptors.UiInterceptor<>(ListPopup.class) {
      @Override
      protected void doIntercept(ListPopup popup) {
        offered.add(popup.getListStep().getTitle());
      }
    });
    return offered;
  }

  private ListPopupStep<Object> launchFindIncludeStep(String... files) {
    myFixture.configureByFiles(files);
    return launchStep();
  }

  private ListPopupStep<Object> launchStep() {
    Ref<ListPopupStep<Object>> stepRef = Ref.create();
    UiInterceptors.registerPossible(getTestRootDisposable(), new UiInterceptors.UiInterceptor<>(ListPopup.class) {
      @Override
      protected void doIntercept(ListPopup popup) {
        //noinspection unchecked
        stepRef.set((ListPopupStep<Object>) popup.getListStep());
      }
    });
    launchIntention("Find include");
    PlatformTestUtil.dispatchAllEventsInIdeEventQueue();
    assertNotNull("no popup was shown", stepRef.get());
    return stepRef.get();
  }

  private void doNothingOfferedTest(String... files) {
    List<String> offered = launchFindInclude(files);
    assertEquals("files offered by the popup: " + offered, 0, offered.size());
    assertEmpty(ErlangIncludeDirectoryUtil.getIncludeDirectories(myFixture.getModule()));
    myFixture.checkResultByFile(files[0]);
  }

  private void doIncludeTest(String expectedIncludePath, String ... files) {
    List<String> offered = launchFindInclude(files);
    assertEquals("files offered by the popup: " + offered, 1, offered.size());
    assertTrue(offered.getFirst(), offered.getFirst().endsWith(files[files.length - 1]));
    List<VirtualFile> includeDirectories = ErlangIncludeDirectoryUtil.getIncludeDirectories(myFixture.getModule());
    assertEquals(1, includeDirectories.size());
    assertTrue(includeDirectories.getFirst().getPath().endsWith(expectedIncludePath));
    List<String> unresolved = ContainerUtil.mapNotNull(myFixture.doHighlighting(), info ->
      info.getDescription() != null && info.getDescription().startsWith("Unresolved include") ? info.getDescription() : null);
    assertEmpty(unresolved);
  }

  private List<String> launchFindInclude(String... files) {
    myFixture.configureByFiles(files);
    List<String> offered = new ArrayList<>();
    UiInterceptors.registerPossible(getTestRootDisposable(), new UiInterceptors.UiInterceptor<>(ListPopup.class) {
      @Override
      protected void doIntercept(ListPopup popup) {
        //noinspection unchecked
        ListPopupStep<Object> step = (ListPopupStep<Object>) popup.getListStep();
        for (Object value : step.getValues()) offered.add(step.getTextFor(value));
        if (!step.getValues().isEmpty()) step.onChosen(step.getValues().getFirst(), true);
      }
    });
    launchIntention("Find include");
    PlatformTestUtil.dispatchAllEventsInIdeEventQueue();
    return offered;
  }
}
