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

package org.intellij.erlang.editor;

import com.intellij.ide.util.importProject.ModuleDescriptor;
import com.intellij.ide.util.importProject.ProjectDescriptor;
import com.intellij.ide.util.projectWizard.ModuleWizardStep;
import com.intellij.ide.util.projectWizard.ProjectJdkForModuleStep;
import com.intellij.ide.util.projectWizard.WizardContext;
import com.intellij.ide.util.projectWizard.importSources.DetectedProjectRoot;
import com.intellij.ide.util.projectWizard.importSources.ProjectFromSourcesBuilder;
import com.intellij.ide.util.projectWizard.importSources.ProjectStructureDetector;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.module.ErlangModuleType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;

import java.io.File;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.List;
import java.util.Set;

public class ErlangProjectStructureDetectorTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final String DATA_PATH = "testData/projectStructureDetector/";

  private final ErlangProjectStructureDetector myDetector = new ErlangProjectStructureDetector();

  public void testRegisteredAsExtension() {
    assertNotNull(ContainerUtil.findInstance(ProjectStructureDetector.EP_NAME.getExtensionList(),
                                             ErlangProjectStructureDetector.class));
  }

  public void testDetectsRootWithErlSourceInSubdirectory() {
    File dir = dataDir("erl");
    List<DetectedProjectRoot> roots = new ArrayList<>();
    assertEquals(ProjectStructureDetector.DirectoryProcessingResult.SKIP_CHILDREN, detect(dir, roots));
    assertEquals(1, roots.size());
    assertEquals(dir, roots.get(0).getDirectory());
    assertEquals("Erlang", roots.get(0).getRootTypeName());
  }

  public void testDetectsRootWithHrlOnly() {
    File dir = dataDir("hrl");
    List<DetectedProjectRoot> roots = new ArrayList<>();
    assertEquals(ProjectStructureDetector.DirectoryProcessingResult.SKIP_CHILDREN, detect(dir, roots));
    assertEquals(1, roots.size());
    assertEquals(dir, roots.get(0).getDirectory());
    assertEquals("Erlang", roots.get(0).getRootTypeName());
  }

  public void testNoRootWithoutErlangFiles() {
    File dir = dataDir("none");
    List<DetectedProjectRoot> roots = new ArrayList<>();
    assertEquals(ProjectStructureDetector.DirectoryProcessingResult.SKIP_CHILDREN, detect(dir, roots));
    assertEmpty(roots);
  }

  public void testSetupCreatesErlangModulePerRoot() {
    File erl = dataDir("erl");
    File hrl = dataDir("hrl");
    ProjectDescriptor descriptor = new ProjectDescriptor();
    myDetector.setupProjectStructure(List.of(root(erl), root(hrl)), descriptor, new TestBuilder(false));

    List<ModuleDescriptor> modules = descriptor.getModules();
    assertEquals(2, modules.size());
    assertModule(modules.get(0), erl);
    assertModule(modules.get(1), hrl);
  }

  public void testSetupWithoutRootsCreatesNoModules() {
    ProjectDescriptor descriptor = new ProjectDescriptor();
    myDetector.setupProjectStructure(Collections.emptyList(), descriptor, new TestBuilder(false));
    assertEmpty(descriptor.getModules());
  }

  public void testSetupSkippedWhenOtherDetectorsFoundRoots() {
    ProjectDescriptor descriptor = new ProjectDescriptor();
    myDetector.setupProjectStructure(List.of(root(dataDir("erl"))), descriptor, new TestBuilder(true));
    assertEmpty(descriptor.getModules());
  }

  public void testSetupKeepsExistingModules() {
    File erl = dataDir("erl");
    File hrl = dataDir("hrl");
    ProjectDescriptor descriptor = new ProjectDescriptor();
    ModuleDescriptor existing = new ModuleDescriptor(hrl, ErlangModuleType.getInstance(), ContainerUtil.emptyList());
    descriptor.setModules(List.of(existing));

    myDetector.setupProjectStructure(List.of(root(erl)), descriptor, new TestBuilder(false));

    List<ModuleDescriptor> modules = descriptor.getModules();
    assertEquals(1, modules.size());
    assertSame(existing, modules.get(0));
  }

  public void testWizardStepsAreErlangSdkStep() {
    List<ModuleWizardStep> steps = myDetector.createWizardSteps(new TestBuilder(false), new ProjectDescriptor(), null);
    assertEquals(1, steps.size());
    assertInstanceOf(steps.get(0), ProjectJdkForModuleStep.class);
  }

  private ProjectStructureDetector.DirectoryProcessingResult detect(@NotNull File dir, @NotNull List<DetectedProjectRoot> roots) {
    File[] children = dir.listFiles();
    assertNotNull(children);
    return myDetector.detectRoots(dir, children, dir, roots);
  }

  private static void assertModule(@NotNull ModuleDescriptor module, @NotNull File contentRoot) {
    assertSame(ErlangModuleType.getInstance(), module.getModuleType());
    assertEquals(Set.of(contentRoot), module.getContentRoots());
  }

  @NotNull
  private static File dataDir(@NotNull String name) {
    File dir = new File(DATA_PATH + name).getAbsoluteFile();
    assertTrue(dir.getPath(), dir.isDirectory());
    return dir;
  }

  @NotNull
  private static DetectedProjectRoot root(@NotNull File dir) {
    return new DetectedProjectRoot(dir) {
      @NotNull
      @Override
      public String getRootTypeName() {
        return "Erlang";
      }
    };
  }

  private class TestBuilder implements ProjectFromSourcesBuilder {
    private final boolean myHasRootsFromOtherDetectors;

    TestBuilder(boolean hasRootsFromOtherDetectors) {
      myHasRootsFromOtherDetectors = hasRootsFromOtherDetectors;
    }

    @NotNull
    @Override
    public Collection<DetectedProjectRoot> getProjectRoots(@NotNull ProjectStructureDetector detector) {
      return Collections.emptyList();
    }

    @NotNull
    @Override
    public ProjectDescriptor getProjectDescriptor(@NotNull ProjectStructureDetector detector) {
      return new ProjectDescriptor();
    }

    @Override
    public String getBaseProjectPath() {
      return new File(DATA_PATH).getAbsolutePath();
    }

    @NotNull
    @Override
    public Set<String> getExistingModuleNames() {
      return Collections.emptySet();
    }

    @NotNull
    @Override
    public Set<String> getExistingProjectLibraryNames() {
      return Collections.emptySet();
    }

    @NotNull
    @Override
    public WizardContext getContext() {
      return new WizardContext(getProject(), getTestRootDisposable());
    }

    @Override
    public boolean hasRootsFromOtherDetectors(ProjectStructureDetector detector) {
      return myHasRootsFromOtherDetectors;
    }

    @Override
    public void setupModulesByContentRoots(ProjectDescriptor projectDescriptor, Collection<? extends DetectedProjectRoot> roots) {
    }
  }
}
