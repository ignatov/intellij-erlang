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

package org.intellij.erlang.build;

import com.intellij.execution.process.ProcessOutput;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.editor.Document;
import com.intellij.openapi.fileEditor.FileDocumentManager;
import com.intellij.openapi.module.Module;
import com.intellij.openapi.util.SystemInfo;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiDocumentManager;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiManager;
import com.intellij.testFramework.InspectionsKt;
import org.intellij.erlang.dialyzer.DialyzerSettings;
import org.intellij.erlang.dialyzer.ErlangDialyzerExternalAnnotator;
import org.intellij.erlang.dialyzer.ErlangDialyzerInspection;
import org.intellij.erlang.jps.model.JpsErlangSdkType;
import org.intellij.erlang.sdk.ErlangSystemUtil;
import org.jetbrains.annotations.NotNull;

import java.io.File;

public class ErlangDialyzerIncludeTest extends ErlangCompilationTestBase {
  private static final String HEADER = "-define(VALUE, ok).\n";
  private static final String MODULE =
    "-module(m).\n" +
    "-include(\"m.hrl\").\n" +
    "-export([t/0]).\n" +
    "-spec t() -> integer().\n" +
    "t() -> ?VALUE.\n";

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    InspectionsKt.enableInspectionTool(getProject(), new ErlangDialyzerInspection(), getTestRootDisposable());
  }

  public void testHeaderInSiblingIncludeDirectory() throws Exception {
    File plt = buildMinimalPlt();
    DialyzerSettings.getInstance(myProject).setCurrentPltPath(plt.getPath());

    Module app = createModuleInOwnDirectoryWithSourceAndTestRoot("app");
    VirtualFile includeDir = addIncludeRoot(app, "include");
    addFileToDirectory(includeDir, "m.hrl", HEADER);
    VirtualFile moduleFile = addSourceFile(app, "m.erl", MODULE);

    PsiFile psiFile = PsiManager.getInstance(myProject).findFile(moduleFile);
    assertNotNull(psiFile);

    ErlangDialyzerExternalAnnotator annotator = new ErlangDialyzerExternalAnnotator();
    ErlangDialyzerExternalAnnotator.State state = annotator.collectInformation(psiFile);
    assertNotNull(state);

    ErlangDialyzerExternalAnnotator.State result = annotator.doAnnotate(state);
    assertNotNull(result);
    String problems = result.problems.toString();
    assertTrue("Expected Dialyzer spec warning on line 4, got: " + problems,
               problems.contains("myLine=4") && problems.contains("Invalid type specification for function m:t/0"));
  }

  public void testHeaderInApplicationRoot() throws Exception {
    File plt = buildMinimalPlt();
    DialyzerSettings.getInstance(myProject).setCurrentPltPath(plt.getPath());

    Module app = createModuleInOwnDirectoryWithSourceAndTestRoot("app");
    VirtualFile moduleFile = addSourceFile(app, "m.erl", MODULE);
    VirtualFile appRoot = moduleFile.getParent().getParent();
    assertNotNull(appRoot);
    addFileToDirectory(appRoot, "m.hrl", HEADER);

    assertSpecWarningOnLine4(moduleFile);
  }

  public void testLocalHeaderTakesPrecedenceOverSiblingInclude() throws Exception {
    File plt = buildMinimalPlt();
    DialyzerSettings.getInstance(myProject).setCurrentPltPath(plt.getPath());

    Module app = createModuleInOwnDirectoryWithSourceAndTestRoot("app");
    VirtualFile includeDir = addIncludeRoot(app, "include");
    addFileToDirectory(includeDir, "m.hrl", "-define(VALUE, 1).\n");
    addSourceFile(app, "m.hrl", HEADER);
    VirtualFile moduleFile = addSourceFile(app, "m.erl", MODULE);

    assertSpecWarningOnLine4(moduleFile);
  }

  public void testUnsavedModuleWithHeaderInSiblingIncludeDirectory() throws Exception {
    File plt = buildMinimalPlt();
    DialyzerSettings.getInstance(myProject).setCurrentPltPath(plt.getPath());

    Module app = createModuleInOwnDirectoryWithSourceAndTestRoot("app");
    VirtualFile includeDir = addIncludeRoot(app, "include");
    addFileToDirectory(includeDir, "m.hrl", HEADER);
    VirtualFile moduleFile = addSourceFile(app, "m.erl", "-module(m).\n-include(\"m.hrl\").\n-export([t/0]).\n-spec t() -> atom().\nt() -> ?VALUE.\n");

    Document document = FileDocumentManager.getInstance().getDocument(moduleFile);
    assertNotNull(document);
    WriteCommandAction.runWriteCommandAction(myProject, () -> document.setText(MODULE));
    PsiDocumentManager.getInstance(myProject).commitDocument(document);
    assertTrue("the edit is not saved", FileDocumentManager.getInstance().isDocumentUnsaved(document));

    assertSpecWarningOnLine4(moduleFile);
  }

  public void testUnsavedLocalHeaderTakesPrecedenceOverSiblingInclude() throws Exception {
    File plt = buildMinimalPlt();
    DialyzerSettings.getInstance(myProject).setCurrentPltPath(plt.getPath());

    Module app = createModuleInOwnDirectoryWithSourceAndTestRoot("app");
    VirtualFile includeDir = addIncludeRoot(app, "include");
    addFileToDirectory(includeDir, "m.hrl", "-define(VALUE, 1).\n");
    addSourceFile(app, "m.hrl", HEADER);
    VirtualFile moduleFile = addSourceFile(app, "m.erl", "-module(m).\n-include(\"m.hrl\").\n-export([t/0]).\n-spec t() -> atom().\nt() -> ?VALUE.\n");

    Document document = FileDocumentManager.getInstance().getDocument(moduleFile);
    assertNotNull(document);
    WriteCommandAction.runWriteCommandAction(myProject, () -> document.setText(MODULE));
    PsiDocumentManager.getInstance(myProject).commitDocument(document);
    assertTrue("the edit is not saved", FileDocumentManager.getInstance().isDocumentUnsaved(document));

    assertSpecWarningOnLine4(moduleFile);
  }

  public void testUnsavedInclTakesPrecedenceOverInc() throws Exception {
    File plt = buildMinimalPlt();
    DialyzerSettings.getInstance(myProject).setCurrentPltPath(plt.getPath());

    Module app = createModuleInOwnDirectoryWithSourceAndTestRoot("app");
    VirtualFile inclDir = addIncludeRoot(app, "incl");
    VirtualFile incDir = addIncludeRoot(app, "inc");
    addFileToDirectory(inclDir, "m.hrl", "-define(VALUE, 1).\n");
    addFileToDirectory(incDir, "m.hrl", HEADER);
    VirtualFile moduleFile = addSourceFile(app, "m.erl", "-module(m).\n-include(\"m.hrl\").\n-export([t/0, u/0]).\n-spec t() -> atom().\nt() -> ?VALUE.\n-spec u() -> atom().\nu() -> ok.\n");

    String edited =
      "-module(m).\n" +
      "-include(\"m.hrl\").\n" +
      "-export([t/0, u/0]).\n" +
      "-spec t() -> integer().\n" +
      "t() -> ?VALUE.\n" +
      "-spec u() -> integer().\n" +
      "u() -> ok.\n";
    Document document = FileDocumentManager.getInstance().getDocument(moduleFile);
    assertNotNull(document);
    WriteCommandAction.runWriteCommandAction(myProject, () -> document.setText(edited));
    PsiDocumentManager.getInstance(myProject).commitDocument(document);
    assertTrue("the edit is not saved", FileDocumentManager.getInstance().isDocumentUnsaved(document));

    PsiFile psiFile = PsiManager.getInstance(myProject).findFile(moduleFile);
    assertNotNull(psiFile);

    ErlangDialyzerExternalAnnotator annotator = new ErlangDialyzerExternalAnnotator();
    ErlangDialyzerExternalAnnotator.State state = annotator.collectInformation(psiFile);
    assertNotNull(state);

    ErlangDialyzerExternalAnnotator.State result = annotator.doAnnotate(state);
    assertNotNull(result);
    String problems = result.problems.toString();
    assertTrue("Expected Dialyzer to run and report u/0 spec warning on line 6, got: " + problems,
               problems.contains("myLine=6") && problems.contains("Invalid type specification for function m:u/0"));
    assertFalse("Expected no false warning on t/0 when incl/m.hrl defines integer, got: " + problems,
                problems.contains("function m:t/0"));
  }

  private void assertSpecWarningOnLine4(@NotNull VirtualFile moduleFile) {
    PsiFile psiFile = PsiManager.getInstance(myProject).findFile(moduleFile);
    assertNotNull(psiFile);

    ErlangDialyzerExternalAnnotator annotator = new ErlangDialyzerExternalAnnotator();
    ErlangDialyzerExternalAnnotator.State state = annotator.collectInformation(psiFile);
    assertNotNull(state);

    ErlangDialyzerExternalAnnotator.State result = annotator.doAnnotate(state);
    assertNotNull(result);
    String problems = result.problems.toString();
    assertTrue("Expected Dialyzer spec warning on line 4, got: " + problems,
               problems.contains("myLine=4") && problems.contains("Invalid type specification for function m:t/0"));
  }

  @NotNull
  private File buildMinimalPlt() throws Exception {
    File pltDir = getTempDir().createDir().toFile();
    File stubErl = new File(pltDir, "p.erl");
    FileUtil.writeToFile(stubErl, "-module(p).\n-export([f/0]).\nf() -> ok.\n");

    String sdkHome = JpsErlangSdkType.getTestsSdkPath();
    String ext = SystemInfo.isWindows ? ".exe" : "";
    String erlc = sdkHome + "/bin/erlc" + ext;
    String dialyzer = sdkHome + "/bin/dialyzer" + ext;

    ProcessOutput erlcOut = ErlangSystemUtil.getProcessOutput(pltDir.getPath(), erlc, "+debug_info", "-o", pltDir.getPath(), stubErl.getPath());
    assertEquals("erlc failed: " + erlcOut.getStdout() + erlcOut.getStderr(), 0, erlcOut.getExitCode());

    File beam = new File(pltDir, "p.beam");
    File plt = new File(pltDir, "p.plt");
    ProcessOutput pltOut = ErlangSystemUtil.getProcessOutput(pltDir.getPath(), dialyzer, "--build_plt", "--output_plt", plt.getPath(), beam.getPath());
    assertTrue("dialyzer --build_plt failed (exit " + pltOut.getExitCode() + "): " + pltOut.getStdout() + pltOut.getStderr(),
               (pltOut.getExitCode() == 0 || pltOut.getExitCode() == 2) && plt.isFile());
    return plt;
  }
}
