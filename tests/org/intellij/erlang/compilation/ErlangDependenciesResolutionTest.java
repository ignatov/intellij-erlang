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

package org.intellij.erlang.compilation;

import com.intellij.compiler.server.BuildManager;
import com.intellij.compiler.server.CompileServerPlugin;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.compiler.CompileContext;
import com.intellij.openapi.compiler.CompileScope;
import com.intellij.openapi.compiler.CompilerMessageCategory;
import com.intellij.openapi.module.Module;
import com.intellij.openapi.module.ModuleType;
import com.intellij.openapi.roots.ModuleRootManager;
import com.intellij.openapi.util.JDOMUtil;
import com.intellij.openapi.util.ThrowableComputable;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.vfs.VfsUtil;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.testFramework.ExtensionTestUtil;
import com.intellij.testFramework.JavaModuleTestCase;
import com.intellij.testFramework.PsiTestUtil;
import com.intellij.util.containers.ContainerUtil;
import com.intellij.util.xmlb.XmlSerializer;
import org.intellij.erlang.configuration.ErlangCompilerSettings;
import org.intellij.erlang.jps.builder.ErlangBuilderUtil;
import org.intellij.erlang.jps.builder.ErlangFileDescriptor;
import org.intellij.erlang.jps.builder.ErlangProjectBuildOrder;
import org.intellij.erlang.module.ErlangModuleType;
import org.jetbrains.annotations.NotNull;

import java.io.File;
import java.io.IOException;
import java.lang.reflect.Proxy;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

public class ErlangDependenciesResolutionTest extends JavaModuleTestCase {
  @Override
  protected void setUp() throws Exception {
    super.setUp();
    setUpModule();
    String sourceDirectoryPath = getSourceDirectoryPath();
    if (directoryExists(sourceDirectoryPath)) {
      setUpSourcePath(sourceDirectoryPath);
    }
    String testsDirectoryPath = getTestsDirectoryPath();
    if (directoryExists(testsDirectoryPath)) {
      setUpTestsPath(testsDirectoryPath);
    }
  }

  @Override
  protected ModuleType getModuleType() {
    return ErlangModuleType.getInstance();
  }

  private void setUpSourcePath(String sourcePath) throws IOException {
    doSetUpSourcePath(sourcePath, false);
  }

  private void setUpTestsPath(String sourcePath) throws IOException {
    doSetUpSourcePath(sourcePath, true);
  }

  private void doSetUpSourcePath(final String sourcePath, boolean isTestSource) throws IOException {
    final String sourceDirectoryName = isTestSource ? "test" : "src";
    // The .iml file is not written to disk until the project is saved, so use its directory instead.
    final String moduleDirPath = myModule.getModuleNioFile().getParent().toString();
    VirtualFile moduleSourceDir = ApplicationManager.getApplication().runWriteAction((ThrowableComputable<VirtualFile, IOException>) () -> {
      VirtualFile moduleSourceDir1 = VfsUtil.createDirectoryIfMissing(moduleDirPath + "/" + sourceDirectoryName);
      FileUtil.copyDirContent(new File(sourcePath), new File(moduleSourceDir1.getPath()));
      VfsUtil.markDirtyAndRefresh(false, true, true, moduleSourceDir1);
      return moduleSourceDir1;
    });
    PsiTestUtil.addSourceRoot(myModule, moduleSourceDir, isTestSource);
  }

  private String getSourceDirectoryPath() {
    return getTestDataRoot() + "src";
  }

  private String getTestsDirectoryPath() {
    return getTestDataRoot() + "test";
  }

  private String getTestDataRoot() {
    return "testData/compilation/" + getTestName(false) + "/";
  }

  private static boolean directoryExists(String dirPath) {
    File dir = new File(dirPath);
    return dir.exists() && dir.isDirectory();
  }

  public void testCyclicDependency() {
    try {
      ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
      fail("Expected a cyclic dependency exception to be thrown.");
    }
    catch (ErlangPrepareDependenciesCompileTask.CyclicDependencyFoundException ignored) {
    }
  }

  public void testDependenciesAreCompiledFirst() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    assertSameErlangFiles(moduleBuildOrder, "parse_transform1", "parse_transform2", "behaviour1", "module1");
  }

  public void testDependenciesWithIncludes() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    assertSameErlangFiles(moduleBuildOrder, "parse_transform1", "header1", "behaviour1", "header2", "module1");
  }

  public void testGuardedMutualIncludes() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> actualModules = ContainerUtil.map(getModulePaths(moduleBuildOrder), path -> FileUtil.getNameWithoutExtension(new File(path)));
    assertContainsElements(actualModules, "m");
  }

  public void testGuardedMutualIncludesWithParseTransform() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> erlangModules = ContainerUtil.mapNotNull(getModulePaths(moduleBuildOrder),
                                                          path -> path.endsWith(".erl") ? FileUtil.getNameWithoutExtension(new File(path)) : null);
    assertOrderedEquals(erlangModules, "pt", "m");
  }

  // b.hrl declares the behaviour of beh.erl, which includes it: erlc compiles beh.erl with only a warning (#1469).
  public void testMutualIncludesThroughModule() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> erlangModules = ContainerUtil.mapNotNull(getModulePaths(moduleBuildOrder),
                                                          path -> path.endsWith(".erl") ? FileUtil.getNameWithoutExtension(new File(path)) : null);
    assertOrderedEquals(erlangModules, "beh");
  }

  public void testMutualIncludesThroughParseTransform() {
    try {
      ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
      fail("Expected a cyclic dependency exception to be thrown.");
    }
    catch (ErlangPrepareDependenciesCompileTask.CyclicDependencyFoundException ignored) {
    }
  }

  // erlc compiles a module that names itself as its behaviour with only a warning "behaviour m undefined" (#1469).
  public void testSelfBehaviour() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    assertSameErlangFiles(moduleBuildOrder, "m");
  }

  public void testSelfBehaviourInHeader() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> erlangModules = ContainerUtil.mapNotNull(getModulePaths(moduleBuildOrder),
                                                          path -> path.endsWith(".erl") ? FileUtil.getNameWithoutExtension(new File(path)) : null);
    assertOrderedEquals(erlangModules, "n");
  }

  public void testSelfBehaviourInHeaderIncludedByOtherModule() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> erlangModules = ContainerUtil.mapNotNull(getModulePaths(moduleBuildOrder),
                                                          path -> path.endsWith(".erl") ? FileUtil.getNameWithoutExtension(new File(path)) : null);
    // a.erl and z.erl sort on both sides of n.erl, so the order holds only through their edges to n.erl.
    assertSameElements(erlangModules, "a", "n", "z");
    assertEquals(erlangModules.toString(), "n", erlangModules.get(0));
  }

  // erlc compiles both modules when a shared header declares both as behaviours (#2304).
  public void testTwoSelfBehavioursInSharedHeader() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> erlangModules = ContainerUtil.mapNotNull(getModulePaths(moduleBuildOrder),
                                                          path -> path.endsWith(".erl") ? FileUtil.getNameWithoutExtension(new File(path)) : null);
    assertSameElements(erlangModules, "b", "n");
  }

  public void testTwoSelfBehavioursInSharedHeaderIncludedByOtherModules() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> erlangModules = ContainerUtil.mapNotNull(getModulePaths(moduleBuildOrder),
                                                          path -> path.endsWith(".erl") ? FileUtil.getNameWithoutExtension(new File(path)) : null);
    assertSameElements(erlangModules, "a", "b", "n", "z");
    assertSameElements(erlangModules.subList(0, 2), "b", "n");
    Map<String, List<String>> dependencies = getDependencies(moduleBuildOrder);
    assertSameElements(dependencies.get("h.hrl"), "b.erl", "n.erl");
    assertSameElements(dependencies.get("a.erl"), "h.hrl");
    assertSameElements(dependencies.get("b.erl"), "h.hrl");
    assertSameElements(dependencies.get("n.erl"), "h.hrl");
    assertSameElements(dependencies.get("z.erl"), "h.hrl");
  }

  public void testMutualBehaviours() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> erlangModules = ContainerUtil.mapNotNull(getModulePaths(moduleBuildOrder),
                                                          path -> path.endsWith(".erl") ? FileUtil.getNameWithoutExtension(new File(path)) : null);
    assertSameElements(erlangModules, "a", "b", "n", "z");
    assertSameElements(erlangModules.subList(0, 2), "b", "n");
  }

  public void testSelfBehaviourAndParseTransformInHeader() {
    try {
      ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
      fail("Expected a cyclic dependency exception to be thrown.");
    }
    catch (ErlangPrepareDependenciesCompileTask.CyclicDependencyFoundException ignored) {
    }
  }

  public void testGuardedSelfParseTransformInHeader() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> erlangModules = ContainerUtil.mapNotNull(getModulePaths(moduleBuildOrder),
                                                          path -> path.endsWith(".erl") ? FileUtil.getNameWithoutExtension(new File(path)) : null);
    assertSameElements(erlangModules, "a", "pt", "z");
    assertEquals(erlangModules.toString(), "pt", erlangModules.get(0));
  }

  public void testIfFalseGuardedSelfParseTransformInHeader() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> erlangModules = ContainerUtil.mapNotNull(getModulePaths(moduleBuildOrder),
                                                          path -> path.endsWith(".erl") ? FileUtil.getNameWithoutExtension(new File(path)) : null);
    assertSameElements(erlangModules, "a", "pt", "z");
    assertEquals(erlangModules.toString(), "pt", erlangModules.get(0));
  }

  public void testIfdefUndefinedGuardedSelfParseTransformInHeader() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> erlangModules = ContainerUtil.mapNotNull(getModulePaths(moduleBuildOrder),
                                                          path -> path.endsWith(".erl") ? FileUtil.getNameWithoutExtension(new File(path)) : null);
    assertSameElements(erlangModules, "a", "pt", "z");
    assertEquals(erlangModules.toString(), "pt", erlangModules.get(0));
  }

  public void testIfndefPredefinedGuardedSelfParseTransformInHeader() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> erlangModules = ContainerUtil.mapNotNull(getModulePaths(moduleBuildOrder),
                                                          path -> path.endsWith(".erl") ? FileUtil.getNameWithoutExtension(new File(path)) : null);
    assertSameElements(erlangModules, "a", "pt", "z");
    assertEquals(erlangModules.toString(), "pt", erlangModules.get(0));
  }

  public void testIfndefPredefinedElseSelfParseTransform() {
    try {
      ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
      fail("Expected a cyclic dependency exception to be thrown.");
    }
    catch (ErlangPrepareDependenciesCompileTask.CyclicDependencyFoundException ignored) {
    }
  }

  public void testMutualBehavioursWithParseTransform() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> erlangModules = ContainerUtil.mapNotNull(getModulePaths(moduleBuildOrder),
                                                          path -> path.endsWith(".erl") ? FileUtil.getNameWithoutExtension(new File(path)) : null);
    assertSameElements(erlangModules, "pt", "b", "n");
    assertEquals(erlangModules.toString(), "pt", erlangModules.get(0));
  }

  public void testTestsDependency() throws Exception {
    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    assertSameErlangFiles(moduleBuildOrder, "src_parse_transform", "test_parse_transform", "test");
  }

  public void testLargeModuleDoesNotBreakBuildOrder() throws Exception {
    // A module above the code assistance limit (idea.max.intellisense.filesize) gets no Erlang PSI, but erlc compiles it.
    String moduleSourceDirPath = myModule.getModuleNioFile().getParent().toString() + "/src";
    StringBuilder text = new StringBuilder("-module(big).\n-export([f/0]).\n\nf() -> ok.\n");
    String commentLine = "%" + "x".repeat(99) + "\n";
    while (text.length() < 3_000_000) text.append(commentLine);
    File bigFile = new File(moduleSourceDirPath, "big.erl");
    FileUtil.writeToFile(bigFile, text.toString());
    VfsUtil.markDirtyAndRefresh(false, true, true, new File(moduleSourceDirPath));

    List<ErlangFileDescriptor> moduleBuildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> actualModules = ContainerUtil.map(getModulePaths(moduleBuildOrder), path -> FileUtil.getNameWithoutExtension(new File(path)));
    assertSameElements(actualModules, "big", "module1");
  }

  public void testLargeModuleDependsOnAllHeaders() throws Exception {
    writeAboveSizeLimit("big.erl", "-module(big).\n-include(\"header1.hrl\").\n");
    Map<String, List<String>> dependencies = getDependencies(ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule));
    assertSameElements(dependencies.get("big.erl"), "header1.hrl", "header2.hrl");
    assertEmpty(dependencies.get("module1.erl"));
  }

  public void testLargeHeaderIsDependencyOfAllModules() throws Exception {
    writeAboveSizeLimit("big.hrl", "-include(\"header1.hrl\").\n");
    Map<String, List<String>> dependencies = getDependencies(ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule));
    assertSameElements(dependencies.get("big.hrl"), "header1.hrl");
    assertEmpty(dependencies.get("header1.hrl"));
    assertSameElements(dependencies.get("module1.erl"), "big.hrl");
    assertSameElements(dependencies.get("module2.erl"), "header1.hrl", "big.hrl");
  }

  public void testLargeHeaderWithParseTransformInHeaderIsNotCyclic() throws Exception {
    writeAboveSizeLimit("big.hrl", "-define(X, 1).\n");
    List<ErlangFileDescriptor> buildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> files = ContainerUtil.map(getModulePaths(buildOrder), path -> new File(path).getName());
    assertTrue(files.toString(), files.indexOf("pt.erl") < files.indexOf("m.erl"));
    Map<String, List<String>> dependencies = getDependencies(buildOrder);
    assertSameElements(dependencies.get("m.erl"), "h.hrl", "big.hrl");
    assertSameElements(dependencies.get("pt.erl"), "big.hrl");
  }

  public void testLargeParseTransformAndBehaviourAreDependencies() throws Exception {
    writeAboveSizeLimit("pt.erl", "-module(pt).\n-export([parse_transform/2]).\n\nparse_transform(Forms, _Options) -> Forms.\n");
    writeAboveSizeLimit("beh.erl", "-module(beh).\n-callback init() -> ok.\n");
    List<ErlangFileDescriptor> buildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> files = ContainerUtil.map(getModulePaths(buildOrder), path -> new File(path).getName());
    Map<String, List<String>> dependencies = getDependencies(buildOrder);
    assertSameElements(dependencies.get("m.erl"), "pt.erl", "beh.erl");
    assertTrue(files.toString(), files.indexOf("pt.erl") < files.indexOf("m.erl"));
    assertTrue(files.toString(), files.indexOf("beh.erl") < files.indexOf("m.erl"));
  }

  // The guessed edges of a module without Erlang PSI to every header are no includes of its own behaviour (#1469).
  public void testLargeBehavioursInHeader() throws Exception {
    writeAboveSizeLimit("abig.erl", "-module(abig).\n-callback init() -> ok.\n");
    writeAboveSizeLimit("zbig.erl", "-module(zbig).\n-callback init() -> ok.\n");
    List<ErlangFileDescriptor> buildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> files = ContainerUtil.map(getModulePaths(buildOrder), path -> new File(path).getName());
    assertTrue(files.toString(), files.indexOf("abig.erl") < files.indexOf("m.erl"));
    assertTrue(files.toString(), files.indexOf("zbig.erl") < files.indexOf("m.erl"));
  }

  public void testLargeParseTransformInHeaderIsNotCyclic() throws Exception {
    writeAboveSizeLimit("pt.erl", "-module(pt).\n-export([parse_transform/2]).\n\nparse_transform(Forms, _Options) -> Forms.\n");
    List<ErlangFileDescriptor> buildOrder = ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule);
    List<String> files = ContainerUtil.map(getModulePaths(buildOrder), path -> new File(path).getName());
    assertTrue(files.toString(), files.indexOf("pt.erl") < files.indexOf("m.erl"));
    Map<String, List<String>> dependencies = getDependencies(buildOrder);
    assertSameElements(dependencies.get("h.hrl"), "pt.erl");
    assertSameElements(dependencies.get("pt.erl"), "h.hrl");
  }

  public void testLargeParseTransformOfHeaderParseTransformIsBuiltFirst() throws Exception {
    String text = "-module(%s).\n-export([parse_transform/2]).\n\nparse_transform(Forms, _Options) -> Forms.\n";
    writeAboveSizeLimit("abig.erl", String.format(text, "abig"));
    writeAboveSizeLimit("zbig.erl", String.format(text, "zbig"));
    List<String> files = ContainerUtil.map(getModulePaths(ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule)),
                                           path -> new File(path).getName());
    assertTrue(files.toString(), files.indexOf("abig.erl") < files.indexOf("x.erl"));
    assertTrue(files.toString(), files.indexOf("zbig.erl") < files.indexOf("x.erl"));
    assertTrue(files.toString(), files.indexOf("x.erl") < files.indexOf("m.erl"));
  }

  public void testLargeModulesAfterParseTransformInHeaderWithGuardedCycle() throws Exception {
    List<String> largeModules = List.of("abig.erl", "zbig.erl", "big1.erl", "mbig.erl");
    for (String largeModule : largeModules) {
      writeAboveSizeLimit(largeModule, "-module(" + FileUtil.getNameWithoutExtension(largeModule) + ").\n-include(\"h.hrl\").\n");
    }
    List<String> files = ContainerUtil.map(getModulePaths(ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule)),
                                           path -> new File(path).getName());
    for (String largeModule : largeModules) {
      assertTrue(files.toString(), files.indexOf("pt.erl") < files.indexOf(largeModule));
    }
  }

  public void testLargeModulesAfterParseTransformInHeaderWithLargeParseTransformCycle() throws Exception {
    writeAboveSizeLimit("lpt.erl", "-module(lpt).\n-export([parse_transform/2]).\n\nparse_transform(Forms, _Options) -> Forms.\n");
    List<String> largeModules = List.of("abig.erl", "zbig.erl", "rbig.erl", "mbig.erl", "big1.erl", "big2.erl");
    for (String largeModule : largeModules) {
      writeAboveSizeLimit(largeModule, "-module(" + FileUtil.getNameWithoutExtension(largeModule) + ").\n-include(\"h2.hrl\").\n");
    }
    List<String> files = ContainerUtil.map(getModulePaths(ErlangPrepareDependenciesCompileTask.getBuildOrder(myModule)),
                                           path -> new File(path).getName());
    assertTrue(files.toString(), files.indexOf("lpt.erl") < files.indexOf("m.erl"));
    for (String largeModule : ContainerUtil.append(largeModules, "lpt.erl")) {
      assertTrue(files.toString(), files.indexOf("q.erl") < files.indexOf(largeModule));
    }
  }

  public void testExecuteWithoutErlangModules() {
    // Without the early return the missing build process plugin would be reported.
    ExtensionTestUtil.maskExtensions(CompileServerPlugin.EP_NAME, List.of(), getTestRootDisposable());
    List<String> messages = new ArrayList<>();
    assertTrue(new ErlangPrepareDependenciesCompileTask().execute(createCompileContext(messages)));
    assertEmpty(messages);
  }

  public void testExecuteWithoutBuildProcessPlugin() {
    ExtensionTestUtil.maskExtensions(CompileServerPlugin.EP_NAME, List.of(), getTestRootDisposable());
    List<String> messages = new ArrayList<>();
    assertFalse(new ErlangPrepareDependenciesCompileTask().execute(createCompileContext(messages, myModule)));
    assertOrderedEquals(messages, "ERROR: The Erlang plugin does not register its build process plugin, " +
                                  "so Erlang modules can't be compiled. Reinstall the Erlang plugin.");
  }

  public void testExecuteReportsCyclicDependency() throws IOException {
    File buildOrderFile = getBuildOrderFile();
    FileUtil.delete(buildOrderFile);
    List<String> messages = new ArrayList<>();
    assertFalse(new ErlangPrepareDependenciesCompileTask().execute(createCompileContext(messages, myModule)));
    assertEquals(messages.toString(), 1, messages.size());
    Matcher matcher = Pattern.compile("ERROR: Cyclic erlang module dependency detected. Check files (.+) and (.+) " +
                                      "or their dependencies\\(parse_transform, behaviour, include\\)").matcher(messages.get(0));
    assertTrue(messages.get(0), matcher.matches());
    List<String> cycle = List.of("module1.erl", "behaviour1.erl", "module2.erl");
    String first = new File(matcher.group(1)).getName();
    String last = new File(matcher.group(2)).getName();
    assertContainsElements(cycle, first, last);
    assertFalse(first, first.equals(last));
    assertFalse(buildOrderFile.exists());
  }

  public void testExecuteWritesBuildOrder() throws Exception {
    File buildOrderFile = getBuildOrderFile();
    FileUtil.delete(buildOrderFile);
    try {
      List<String> messages = new ArrayList<>();
      assertTrue(new ErlangPrepareDependenciesCompileTask().execute(createCompileContext(messages, myModule)));
      assertEmpty(messages);
      ErlangProjectBuildOrder buildOrder = XmlSerializer.deserialize(JDOMUtil.load(buildOrderFile.toPath()), ErlangProjectBuildOrder.class);
      List<String> files = ContainerUtil.map(getModulePaths(buildOrder.myErlangFiles), path -> new File(path).getName());
      assertOrderedEquals(files, "pt.erl", "m.erl");
      Map<String, List<String>> dependencies = getDependencies(buildOrder.myErlangFiles);
      assertEmpty(dependencies.get("pt.erl"));
      assertOrderedEquals(dependencies.get("m.erl"), "pt.erl");
    }
    finally {
      FileUtil.delete(buildOrderFile);
    }
  }

  public void testExecuteReportsUnwritableBuildOrder() throws IOException {
    // A file in place of the builder directory makes writing the build order fail.
    File builderDirectory = getBuildOrderFile().getParentFile();
    FileUtil.delete(builderDirectory);
    FileUtil.writeToFile(builderDirectory, "");
    try {
      List<String> messages = new ArrayList<>();
      assertTrue(new ErlangPrepareDependenciesCompileTask().execute(createCompileContext(messages, myModule)));
      assertOrderedEquals(messages, "WARNING: Failed to submit dependencies info to compiler.");
      assertTrue(builderDirectory.isFile());
    }
    finally {
      FileUtil.delete(builderDirectory);
    }
  }

  public void testExecuteDelegatesToRebar() throws IOException {
    VirtualFile contentRoot = ModuleRootManager.getInstance(myModule).getContentRoots()[0];
    FileUtil.writeToFile(new File(contentRoot.getPath(), "rebar.config"), "{erl_opts, [debug_info]}.\n");
    VfsUtil.markDirtyAndRefresh(false, true, true, contentRoot);
    File buildOrderFile = getBuildOrderFile();
    FileUtil.delete(buildOrderFile);
    ErlangCompilerSettings compilerSettings = ErlangCompilerSettings.getInstance(myProject);
    compilerSettings.setUseRebarCompilerEnabled(true);
    try {
      // The modules form a cycle, which the build order would report: rebar orders them itself.
      List<String> messages = new ArrayList<>();
      assertTrue(new ErlangPrepareDependenciesCompileTask().execute(createCompileContext(messages, myModule)));
      assertEmpty(messages);
      assertFalse(buildOrderFile.exists());
    }
    finally {
      compilerSettings.setUseRebarCompilerEnabled(false);
    }
  }

  public void testCyclicDependencyExceptionWithoutCycle() {
    ErlangPrepareDependenciesCompileTask.CyclicDependencyFoundException e =
      new ErlangPrepareDependenciesCompileTask.CyclicDependencyFoundException(null);
    assertEquals("", e.getFirstFileInCycle());
    assertEquals("", e.getLastFileInCycle());
  }

  @NotNull
  private File getBuildOrderFile() {
    File projectSystemDirectory = BuildManager.getInstance().getProjectSystemDirectory(myProject);
    return new File(new File(projectSystemDirectory, ErlangBuilderUtil.BUILDER_DIRECTORY), ErlangBuilderUtil.BUILD_ORDER_FILE_NAME);
  }

  @NotNull
  private CompileContext createCompileContext(@NotNull List<String> messages, @NotNull Module... modules) {
    CompileScope scope = (CompileScope)Proxy.newProxyInstance(getClass().getClassLoader(), new Class<?>[]{CompileScope.class}, (proxy, method, args) -> {
      if (method.getName().equals("getAffectedModules")) return modules;
      throw new UnsupportedOperationException(method.toString());
    });
    return (CompileContext)Proxy.newProxyInstance(getClass().getClassLoader(), new Class<?>[]{CompileContext.class}, (proxy, method, args) -> {
      switch (method.getName()) {
        case "getProject":
          return myProject;
        case "getCompileScope":
          return scope;
        case "addMessage":
          if (args.length == 5 && args[0] instanceof CompilerMessageCategory) {
            messages.add(args[0] + ": " + args[1]);
            return null;
          }
        default:
          throw new UnsupportedOperationException(method.toString());
      }
    });
  }

  private void writeAboveSizeLimit(String fileName, String text) throws IOException {
    // A file above the code assistance limit (idea.max.intellisense.filesize) gets no Erlang PSI, but erlc compiles it.
    String moduleSourceDirPath = myModule.getModuleNioFile().getParent().toString() + "/src";
    StringBuilder builder = new StringBuilder(text);
    String commentLine = "%" + "x".repeat(99) + "\n";
    while (builder.length() < 3_000_000) builder.append(commentLine);
    FileUtil.writeToFile(new File(moduleSourceDirPath, fileName), builder.toString());
    VfsUtil.markDirtyAndRefresh(false, true, true, new File(moduleSourceDirPath));
  }

  @NotNull
  private static Map<String, List<String>> getDependencies(List<ErlangFileDescriptor> buildOrder) {
    Map<String, List<String>> dependencies = new HashMap<>();
    for (ErlangFileDescriptor descriptor : buildOrder) {
      dependencies.put(new File(descriptor.myPath).getName(),
                       ContainerUtil.map(descriptor.myDependencies, path -> new File(path).getName()));
    }
    return dependencies;
  }

  private static void assertSameErlangFiles(List<ErlangFileDescriptor> moduleBuildOrder,
                                            String... expectedModules) {
    List<String> actualModules = ContainerUtil.map(getModulePaths(moduleBuildOrder), path -> FileUtil.getNameWithoutExtension(new File(path)));
    assertOrderedEquals(actualModules, expectedModules);
  }

  @NotNull
  private static List<String> getModulePaths(List<ErlangFileDescriptor> buildOrder) {
    return ContainerUtil.mapNotNull(buildOrder, erlangFileDescriptor -> erlangFileDescriptor.myPath);
  }
}