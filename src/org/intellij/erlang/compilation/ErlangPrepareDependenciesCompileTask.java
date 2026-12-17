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

package org.intellij.erlang.compilation;

import com.intellij.compiler.server.BuildManager;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.compiler.CompileContext;
import com.intellij.openapi.compiler.CompileScope;
import com.intellij.openapi.compiler.CompileTask;
import com.intellij.openapi.compiler.CompilerMessageCategory;
import com.intellij.openapi.diagnostic.Logger;
import com.intellij.openapi.module.Module;
import com.intellij.openapi.progress.ProgressManager;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.util.Computable;
import com.intellij.openapi.util.JDOMUtil;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.openapi.vfs.VfsUtilCore;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiManager;
import com.intellij.psi.search.GlobalSearchScope;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.psi.util.PsiUtilCore;
import com.intellij.util.ObjectUtils;
import com.intellij.util.containers.ContainerUtil;
import com.intellij.util.containers.MultiMap;
import com.intellij.util.graph.DFSTBuilder;
import com.intellij.util.graph.GraphGenerator;
import com.intellij.util.graph.InboundSemiGraph;
import com.intellij.util.xmlb.SkipDefaultValuesSerializationFilters;
import com.intellij.util.xmlb.XmlSerializationException;
import com.intellij.util.xmlb.XmlSerializer;
import org.intellij.erlang.configuration.ErlangCompilerSettings;
import org.intellij.erlang.facet.ErlangFacet;
import org.intellij.erlang.index.ErlangModuleIndex;
import org.intellij.erlang.jps.builder.ErlangBuilderUtil;
import org.intellij.erlang.jps.builder.ErlangFileDescriptor;
import org.intellij.erlang.jps.builder.ErlangProjectBuildOrder;
import org.intellij.erlang.parser.ErlangParserUtil;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.jdom.Document;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;
import org.jetbrains.annotations.TestOnly;

import java.io.File;
import java.io.IOException;
import java.util.*;

import static org.intellij.erlang.utils.ErlangModulesUtil.getErlangHeaderFiles;
import static org.intellij.erlang.utils.ErlangModulesUtil.getErlangModuleFiles;

public class ErlangPrepareDependenciesCompileTask implements CompileTask {
  private static final Logger LOG = Logger.getInstance(ErlangPrepareDependenciesCompileTask.class);

  @Override
  public boolean execute(final CompileContext context) {
    Project project = context.getProject();
    CompileScope scope = context.getCompileScope();
    if (!ErlangCompilationUtil.hasErlangModules(scope)) {
      return true;
    }
    String compileServerPluginProblem = ErlangCompilationUtil.findCompileServerPluginProblem();
    if (compileServerPluginProblem != null) {
      // Without the JPS plugin the build process copies .erl files to the output and reports success (#1077).
      LOG.warn(compileServerPluginProblem);
      context.addMessage(CompilerMessageCategory.ERROR,
                         compileServerPluginProblem + ", so Erlang modules can't be compiled. Reinstall the Erlang plugin.",
                         null, -1, -1);
      return false;
    }
    if (!ErlangCompilationUtil.hasModulesCompiledWithErlc(project, scope)) {
      // delegate dependencies resolution to rebar
      return true;
    }
    LOG.info("Prepare build order for project " + project.getName());

    File projectSystemDirectory = BuildManager.getInstance().getProjectSystemDirectory(project);
    ErlangProjectBuildOrder projectBuildOrder = ApplicationManager.getApplication().runReadAction((Computable<ErlangProjectBuildOrder>) () -> getProjectBuildOrder(context));
    if (projectBuildOrder == null) {
      return false; // errors are reported to context.
    }
    writeBuildOrder(context, projectSystemDirectory, projectBuildOrder);
    return true;
  }

  private static void writeBuildOrder(@NotNull CompileContext context,
                                      @NotNull File projectSystemDirectory,
                                      @NotNull ErlangProjectBuildOrder projectBuildOrder) {
    try {
      LOG.debug("Serialize build order");
      Document serializedDocument = new Document(XmlSerializer.serialize(projectBuildOrder, new SkipDefaultValuesSerializationFilters(new ErlangProjectBuildOrder())));
      File parentDir = new File(projectSystemDirectory, ErlangBuilderUtil.BUILDER_DIRECTORY);
      //noinspection ResultOfMethodCallIgnored
      parentDir.mkdirs();
      File file = new File(parentDir, ErlangBuilderUtil.BUILD_ORDER_FILE_NAME);
      LOG.debug("Write build order to " + file.getAbsolutePath());
      JDOMUtil.writeDocument(serializedDocument, file.toPath(), System.lineSeparator());
    }
    catch (XmlSerializationException e) {
      LOG.error("Can't serialize build order object.", e);
      addPrepareDependenciesFailedMessage(context);
    }
    catch (IOException e) {
      LOG.warn("Some I/O errors occurred while writing build orders to file", e);
      addPrepareDependenciesFailedMessage(context);
    }
  }

  private static void addPrepareDependenciesFailedMessage(@NotNull CompileContext context) {
    context.addMessage(CompilerMessageCategory.WARNING, "Failed to submit dependencies info to compiler.", null, -1, -1);
  }

  @TestOnly
  @NotNull
  static List<ErlangFileDescriptor> getBuildOrder(@NotNull Module module) throws CyclicDependencyFoundException {
    return getTopologicallySortedFileDescriptors(module);
  }

  @Nullable
  private static ErlangProjectBuildOrder getProjectBuildOrder(@NotNull CompileContext context) {
    try {
      Module[] modulesToCompile = context.getCompileScope().getAffectedModules();
      return new ErlangProjectBuildOrder(getTopologicallySortedFileDescriptors(modulesToCompile));
    }
    catch (CyclicDependencyFoundException e) {
      String message = "Cyclic erlang module dependency detected. Check files " +
                       e.getFirstFileInCycle() + " and " + e.getLastFileInCycle() +
                       " or their dependencies(parse_transform, behaviour, include)";
      LOG.debug(message, e);
      context.addMessage(CompilerMessageCategory.ERROR, message, null, -1, -1);
      return null;
    }
  }

  @NotNull
  private static List<String> getGlobalParseTransforms(@NotNull Module module) {
    ErlangFacet erlangFacet = ErlangFacet.getFacet(module);
    return erlangFacet != null ? erlangFacet.getConfiguration().getParseTransforms() : ContainerUtil.emptyList();
  }

  @NotNull
  private static List<ErlangFileDescriptor> getTopologicallySortedFileDescriptors(@NotNull Module... modulesToCompile) throws CyclicDependencyFoundException {
    final ErlangFilesDependencyGraph semiGraph = ErlangFilesDependencyGraph.createSemiGraph(modulesToCompile);
    DFSTBuilder<String> builder = new DFSTBuilder<>(GraphGenerator.generate(semiGraph));
    List<String> sortedNodes = builder.getSortedNodes();
    if (!builder.isAcyclic()) {
      checkNoParseTransformCycles(semiGraph);
      sortedNodes = orderCyclesByKnownEdges(builder, semiGraph);
    }
    return ContainerUtil.map(sortedNodes, filePath -> new ErlangFileDescriptor(filePath, semiGraph.getDependencies(filePath)));
  }

  // The order inside a cycle is arbitrary, so the files of a cycle are ordered by their known edges alone:
  // there the guessed edges of a module without Erlang PSI must not override a known edge.
  @NotNull
  private static List<String> orderCyclesByKnownEdges(@NotNull DFSTBuilder<String> builder,
                                                      @NotNull ErlangFilesDependencyGraph semiGraph) {
    Map<String, Collection<String>> componentsByNode = new HashMap<>();
    for (Collection<String> component : builder.getComponents()) {
      for (String filePath : component) {
        componentsByNode.put(filePath, component);
      }
    }
    List<String> sortedNodes = new ArrayList<>();
    Set<Collection<String>> orderedComponents = new HashSet<>();
    for (String filePath : builder.getSortedNodes()) {
      Collection<String> component = componentsByNode.get(filePath);
      if (component == null || component.size() < 2) {
        sortedNodes.add(filePath);
      }
      else if (orderedComponents.add(component)) {
        Set<String> members = new HashSet<>(component);
        InboundSemiGraph<String> componentGraph = new InboundSemiGraph<>() {
          @NotNull
          @Override
          public Collection<String> getNodes() {
            return component;
          }

          @NotNull
          @Override
          public Iterator<String> getIn(String node) {
            return ContainerUtil.filter(semiGraph.getKnownOrderingDependencies(node), members::contains).iterator();
          }
        };
        sortedNodes.addAll(new DFSTBuilder<>(GraphGenerator.generate(componentGraph)).getSortedNodes());
      }
    }
    return sortedNodes;
  }

  // Headers are not compiled, guarded headers may include each other, and erlc only warns for undefined behaviours,
  // so only cycles containing an active parse_transform dependency are errors.
  // The guessed edges of a module without Erlang PSI can't prove a cycle, so the check leaves them out.
  private static void checkNoParseTransformCycles(@NotNull ErlangFilesDependencyGraph semiGraph) throws CyclicDependencyFoundException {
    InboundSemiGraph<String> knownGraph = new InboundSemiGraph<>() {
      @NotNull
      @Override
      public Collection<String> getNodes() {
        return semiGraph.getNodes();
      }

      @NotNull
      @Override
      public Iterator<String> getIn(String filePath) {
        return semiGraph.getKnownOrderingDependencies(filePath).iterator();
      }
    };
    DFSTBuilder<String> builder = new DFSTBuilder<>(GraphGenerator.generate(knownGraph));
    for (Collection<String> component : builder.getComponents()) {
      ProgressManager.checkCanceled();
      Set<String> members = new HashSet<>(component);
      if (!hasParseTransformInComponent(semiGraph, component, members)) continue;
      for (String filePath : component) {
        if (semiGraph.isHeader(filePath)) continue;
        for (String parseTransform : semiGraph.getActiveParseTransformDependencies(filePath)) {
          if (members.contains(parseTransform)) {
            throw new CyclicDependencyFoundException(Map.entry(filePath, parseTransform));
          }
        }
      }
    }
  }

  private static boolean hasParseTransformInComponent(@NotNull ErlangFilesDependencyGraph semiGraph,
                                                      @NotNull Collection<String> component,
                                                      @NotNull Set<String> members) {
    for (String filePath : component) {
      for (String parseTransform : semiGraph.getParseTransformDependencies(filePath)) {
        if (members.contains(parseTransform)) {
          return true;
        }
      }
    }
    return false;
  }

  @NotNull
  private static String getPath(@NotNull VirtualFile file) {
    File ioFile = VfsUtilCore.virtualToIoFile(file);
    return ErlangBuilderUtil.getPath(ioFile);
  }

  private static class ErlangFilesDependencyGraph implements InboundSemiGraph<String> {
    private final Project myProject;
    private final PsiManager myPsiManager;
    private final Set<String> myHeaders = new HashSet<>();
    private final Set<String> myHeadersWithoutPsi = new HashSet<>();
    // Module files without Erlang PSI by module name: the module index leaves out files above the size limit.
    private final MultiMap<String, VirtualFile> myModulesWithoutPsi = new MultiMap<>();
    private final Set<String> myModulePathsWithoutPsi = new HashSet<>();
    private final Map<String, List<String>> myPathsToDependenciesMap = new HashMap<>();
    // The dependencies that order the build and are checked for cycles: myPathsToDependenciesMap without the guessed edges
    // into and out of headers without Erlang PSI, which could close a cycle through a parse transform or behaviour.
    private static final Set<String> PREDEFINED_MACROS = Set.of(
      "FILE", "LINE", "MACHINE", "BEAM", "OTP_RELEASE", "FEATURE_AVAILABLE", "FEATURE_ENABLED");

    private final Map<String, List<String>> myPathsToOrderingDependenciesMap = new HashMap<>();
    private final Map<String, List<String>> myPathsToParseTransformDependenciesMap = new HashMap<>();
    private final Map<String, VirtualFile> myPathsToVirtualFiles = new HashMap<>();
    private final Map<String, Module> myPathsToModules = new HashMap<>();
    private final Map<String, List<String>> myPathsToGlobalParseTransformDependenciesMap = new HashMap<>();
    private final Set<String> myTestPaths = new HashSet<>();

    private ErlangFilesDependencyGraph(@NotNull Module[] modulesToCompile) {
      assert modulesToCompile.length > 0;
      myProject = modulesToCompile[0].getProject();
      myPsiManager = PsiManager.getInstance(myProject);
      collectHeaderPaths(modulesToCompile);
      collectModulesWithoutPsi(modulesToCompile);
      for (Module module : modulesToCompile) {
        buildDependenciesMap(module);
      }
    }

    @NotNull
    public static ErlangFilesDependencyGraph createSemiGraph(@NotNull Module[] modulesToCompile) {
      return new ErlangFilesDependencyGraph(modulesToCompile);
    }

    private void collectHeaderPaths(@NotNull Module[] modulesToCompile) {
      for (Module module : modulesToCompile) {
        collectHeaderPaths(getErlangHeaderFiles(module, false));
        collectHeaderPaths(getErlangHeaderFiles(module, true));
      }
    }

    private void collectHeaderPaths(@NotNull Collection<VirtualFile> headers) {
      for (VirtualFile header : headers) {
        String path = getPath(header);
        myHeaders.add(path);
        if (getErlangFile(header) == null) {
          myHeadersWithoutPsi.add(path);
        }
      }
    }

    private void collectModulesWithoutPsi(@NotNull Module[] modulesToCompile) {
      for (Module module : modulesToCompile) {
        for (VirtualFile file : ContainerUtil.concat(getErlangModuleFiles(module, false), getErlangModuleFiles(module, true))) {
          if (getErlangFile(file) == null) {
            myModulesWithoutPsi.putValue(file.getNameWithoutExtension(), file);
            myModulePathsWithoutPsi.add(getPath(file));
          }
        }
      }
    }

    @NotNull
    @Override
    public Collection<String> getNodes() {
      return myPathsToDependenciesMap.keySet();
    }

    @Override
    @NotNull
    public Iterator<String> getIn(@NotNull String filePath) {
      return myPathsToOrderingDependenciesMap.get(filePath).iterator();
    }

    @NotNull
    public List<String> getOrderingDependencies(@NotNull String filePath) {
      return Objects.requireNonNull(myPathsToOrderingDependenciesMap.get(filePath));
    }

    // The ordering dependencies without the guessed edges from a module without Erlang PSI to every header.
    @NotNull
    public List<String> getKnownOrderingDependencies(@NotNull String filePath) {
      List<String> dependencies = getOrderingDependencies(filePath);
      if (!myModulePathsWithoutPsi.contains(filePath)) return dependencies;
      return ContainerUtil.filter(dependencies, dependency -> !myHeaders.contains(dependency));
    }

    public boolean isHeader(@NotNull String filePath) {
      return myHeaders.contains(filePath);
    }

    @NotNull
    public List<String> getParseTransformDependencies(@NotNull String filePath) {
      return Objects.requireNonNull(myPathsToParseTransformDependenciesMap.get(filePath));
    }

    @NotNull
    public Set<String> getActiveParseTransformDependencies(@NotNull String modulePath) {
      Set<String> activeParseTransforms = new HashSet<>(myPathsToGlobalParseTransformDependenciesMap.getOrDefault(modulePath, Collections.emptyList()));
      VirtualFile file = myPathsToVirtualFiles.get(modulePath);
      Module module = myPathsToModules.get(modulePath);
      ErlangFile erlangFile = file != null ? getErlangFile(file) : null;
      if (erlangFile == null || module == null) return activeParseTransforms;

      Set<String> activeNames = new HashSet<>();
      collectActiveParseTransformNames(erlangFile, createInitialMacroStates(module, modulePath), activeNames, new HashSet<>(), true, 0);
      activeParseTransforms.addAll(resolvePathsFromNames(activeNames, module));
      return activeParseTransforms;
    }

    @NotNull
    private Map<String, MacroState> createInitialMacroStates(@NotNull Module module, @NotNull String modulePath) {
      Map<String, MacroState> macroStates = new HashMap<>();
      for (String predefined : PREDEFINED_MACROS) {
        macroStates.put(predefined, MacroState.DEFINED);
      }
      if (myTestPaths.contains(modulePath)) {
        macroStates.put("TEST", MacroState.DEFINED);
      }
      for (String arg : ErlangCompilerSettings.getInstance(module.getProject()).getAdditionalErlcArguments()) {
        if (arg.startsWith("-D") && arg.length() > 2) {
          int eq = arg.indexOf('=', 2);
          String name = eq >= 0 ? arg.substring(2, eq) : arg.substring(2);
          if (!name.isEmpty()) macroStates.put(name, MacroState.DEFINED);
        }
      }
      return macroStates;
    }

    private void collectActiveParseTransformNames(@NotNull ErlangFile file,
                                                  @NotNull Map<String, MacroState> macroStates,
                                                  @NotNull Set<String> activeParseTransforms,
                                                  @NotNull Set<ErlangFile> activeIncludeStack,
                                                  boolean parentDefinitelyActive,
                                                  int depth) {
      if (depth >= 64 || !activeIncludeStack.add(file)) return;
      try {
        Deque<ConditionalBranch> branches = new ArrayDeque<>();
        collectActiveParseTransformNamesInContainer(file, file, macroStates, activeParseTransforms,
                                                    activeIncludeStack, branches, parentDefinitelyActive, depth);
      }
      finally {
        activeIncludeStack.remove(file);
      }
    }

    private void collectActiveParseTransformNamesInContainer(@NotNull PsiElement container,
                                                             @NotNull ErlangFile currentFile,
                                                             @NotNull Map<String, MacroState> macroStates,
                                                             @NotNull Set<String> activeParseTransforms,
                                                             @NotNull Set<ErlangFile> activeIncludeStack,
                                                             @NotNull Deque<ConditionalBranch> branches,
                                                             boolean parentDefinitelyActive,
                                                             int depth) {
      for (PsiElement child = container.getFirstChild(); child != null; child = child.getNextSibling()) {
        ProgressManager.checkCanceled();
        if (PsiUtilCore.getElementType(child) == ErlangParserUtil.DUMMY_BLOCK) {
          collectActiveParseTransformNamesInContainer(child, currentFile, macroStates, activeParseTransforms,
                                                      activeIncludeStack, branches, parentDefinitelyActive, depth);
          continue;
        }
        boolean active = isBranchActive(branches);
        boolean definitelyActive = parentDefinitelyActive && isBranchDefinitelyActive(branches);
        if (child instanceof ErlangMacrosDefinition macrosDefinition) {
          if (active) {
            String name = StringUtil.unquoteString(macrosDefinition.getName(), '\'');
            if (!name.isEmpty()) {
              defineMacro(macroStates, name, definitelyActive);
            }
          }
        }
        else if (child instanceof ErlangInclude include) {
          if (active) {
            for (ErlangFile included : ErlangPsiImplUtil.getDirectlyIncludedFiles(include, currentFile)) {
              collectActiveParseTransformNames(included, macroStates, activeParseTransforms,
                                               activeIncludeStack, definitelyActive, depth + 1);
            }
          }
        }
        else if (child instanceof ErlangIncludeLib includeLib) {
          if (active) {
            for (ErlangFile included : ErlangPsiImplUtil.getDirectlyIncludedFiles(includeLib, currentFile)) {
              collectActiveParseTransformNames(included, macroStates, activeParseTransforms,
                                               activeIncludeStack, definitelyActive, depth + 1);
            }
          }
        }
        else if (child instanceof ErlangAttribute attribute) {
          if (attribute.getModule() != null) {
            if (active) {
              defineMacro(macroStates, "MODULE", definitelyActive);
              defineMacro(macroStates, "MODULE_STRING", definitelyActive);
            }
          }
          else if (attribute.getElseAtomAttribute() != null) {
            ConditionalBranch top = branches.peek();
            if (top != null) {
              if (top.anyTrue) {
                top.state = BranchState.FALSE;
              }
              else if (top.allFalse) {
                top.state = BranchState.TRUE;
                top.anyTrue = true;
                top.allFalse = false;
              }
              else {
                top.state = BranchState.UNKNOWN;
              }
            }
          }
          else if (attribute.getIfAtomAttribute() != null) {
            BranchState state = evaluateCondition(attribute.getIfAtomAttribute().getExpression(), macroStates);
            branches.push(ConditionalBranch.fromState(state));
          }
          else if (attribute.getAtomAttribute() != null) {
            ErlangAtomAttribute atomAttribute = attribute.getAtomAttribute();
            switch (atomAttribute.getName()) {
              case "ifdef" -> {
                BranchState state = lookupMacroState(macroStates, getMacroName(atomAttribute));
                branches.push(ConditionalBranch.fromState(state));
              }
              case "ifndef" -> {
                BranchState state = negate(lookupMacroState(macroStates, getMacroName(atomAttribute)));
                branches.push(ConditionalBranch.fromState(state));
              }
              case "elif" -> {
                ConditionalBranch top = branches.peek();
                if (top != null) {
                  if (top.anyTrue) {
                    top.state = BranchState.FALSE;
                  }
                  else {
                    ErlangAttrVal attrVal = atomAttribute.getAttrVal();
                    ErlangExpression expr = attrVal != null && attrVal.getExpressionList().size() == 1
                                            ? attrVal.getExpressionList().get(0) : null;
                    BranchState state = evaluateCondition(expr, macroStates);
                    top.state = state;
                    if (state == BranchState.TRUE) {
                      top.anyTrue = true;
                      top.allFalse = false;
                    }
                    else if (state == BranchState.UNKNOWN) {
                      top.allFalse = false;
                    }
                  }
                }
              }
              case "endif" -> branches.poll();
              case "undef" -> {
                if (active) {
                  String macroName = getMacroName(atomAttribute);
                  if (macroName != null) {
                    if (definitelyActive) {
                      macroStates.remove(macroName);
                    }
                    else if (macroStates.get(macroName) == MacroState.DEFINED) {
                      macroStates.put(macroName, MacroState.MAYBE_DEFINED);
                    }
                  }
                }
              }
              case "compile" -> {
                if (active) {
                  extractParseTransforms(atomAttribute, activeParseTransforms);
                }
              }
              default -> {
              }
            }
          }
        }
      }
    }

    private static void defineMacro(@NotNull Map<String, MacroState> macroStates,
                                    @NotNull String name,
                                    boolean definitelyActive) {
      if (definitelyActive) {
        macroStates.put(name, MacroState.DEFINED);
      }
      else {
        macroStates.putIfAbsent(name, MacroState.MAYBE_DEFINED);
      }
    }

    @NotNull
    private static BranchState lookupMacroState(@NotNull Map<String, MacroState> macroStates, @Nullable String macroName) {
      if (macroName == null) return BranchState.UNKNOWN;
      MacroState state = macroStates.get(macroName);
      if (state == MacroState.DEFINED) return BranchState.TRUE;
      if (state == MacroState.MAYBE_DEFINED) return BranchState.UNKNOWN;
      return BranchState.FALSE;
    }

    @NotNull
    private static BranchState evaluateCondition(@Nullable ErlangExpression expression,
                                                 @NotNull Map<String, MacroState> macroStates) {
      if (expression == null) return BranchState.UNKNOWN;
      if (expression instanceof ErlangParenthesizedExpression parenthesized) {
        return evaluateCondition(parenthesized.getExpression(), macroStates);
      }
      if (expression instanceof ErlangMaxExpression max) {
        ErlangQAtom qAtom = max.getQAtom();
        if (qAtom != null) {
          String text = qAtom.getText();
          if ("true".equals(text)) return BranchState.TRUE;
          if ("false".equals(text)) return BranchState.FALSE;
        }
        return BranchState.UNKNOWN;
      }
      if (expression instanceof ErlangPrefixExpression prefix) {
        if (prefix.getNot() != null) {
          return negate(evaluateCondition(prefix.getExpression(), macroStates));
        }
        return BranchState.UNKNOWN;
      }
      if (expression instanceof ErlangAndalsoExpression andalso) {
        return and(evaluateCondition(andalso.getLeft(), macroStates), evaluateCondition(andalso.getRight(), macroStates));
      }
      if (expression instanceof ErlangOrelseExpression orelse) {
        return or(evaluateCondition(orelse.getLeft(), macroStates), evaluateCondition(orelse.getRight(), macroStates));
      }
      if (expression instanceof ErlangMultiplicativeExpression mult) {
        if (mult.getAnd() != null) {
          return and(evaluateCondition(mult.getLeft(), macroStates), evaluateCondition(mult.getRight(), macroStates));
        }
        return BranchState.UNKNOWN;
      }
      if (expression instanceof ErlangAdditiveExpression add) {
        if (add.getOr() != null) {
          return or(evaluateCondition(add.getLeft(), macroStates), evaluateCondition(add.getRight(), macroStates));
        }
        if (add.getXor() != null) {
          return xor(evaluateCondition(add.getLeft(), macroStates), evaluateCondition(add.getRight(), macroStates));
        }
        return BranchState.UNKNOWN;
      }
      if (expression instanceof ErlangFunctionCallExpression call && "defined".equals(call.getName())) {
        List<ErlangExpression> args = call.getArgumentList().getExpressionList();
        if (args.size() == 1) {
          String macroName = StringUtil.unquoteString(args.get(0).getText().trim(), '\'');
          if (!macroName.isEmpty()) return lookupMacroState(macroStates, macroName);
        }
      }
      return BranchState.UNKNOWN;
    }

    @NotNull
    private static BranchState negate(@NotNull BranchState state) {
      return switch (state) {
        case TRUE -> BranchState.FALSE;
        case FALSE -> BranchState.TRUE;
        case UNKNOWN -> BranchState.UNKNOWN;
      };
    }

    @NotNull
    private static BranchState and(@NotNull BranchState left, @NotNull BranchState right) {
      if (left == BranchState.FALSE || right == BranchState.FALSE) return BranchState.FALSE;
      if (left == BranchState.TRUE && right == BranchState.TRUE) return BranchState.TRUE;
      return BranchState.UNKNOWN;
    }

    @NotNull
    private static BranchState or(@NotNull BranchState left, @NotNull BranchState right) {
      if (left == BranchState.TRUE || right == BranchState.TRUE) return BranchState.TRUE;
      if (left == BranchState.FALSE && right == BranchState.FALSE) return BranchState.FALSE;
      return BranchState.UNKNOWN;
    }

    @NotNull
    private static BranchState xor(@NotNull BranchState left, @NotNull BranchState right) {
      if (left == BranchState.UNKNOWN || right == BranchState.UNKNOWN) return BranchState.UNKNOWN;
      return left != right ? BranchState.TRUE : BranchState.FALSE;
    }

    private static boolean isBranchActive(@NotNull Deque<ConditionalBranch> branches) {
      for (ConditionalBranch branch : branches) {
        if (branch.state == BranchState.FALSE) return false;
      }
      return true;
    }

    private static boolean isBranchDefinitelyActive(@NotNull Deque<ConditionalBranch> branches) {
      for (ConditionalBranch branch : branches) {
        if (branch.state != BranchState.TRUE) return false;
      }
      return true;
    }

    @Nullable
    private static String getMacroName(@NotNull ErlangAtomAttribute attribute) {
      ErlangMacrosName macrosName = PsiTreeUtil.getChildOfType(attribute, ErlangMacrosName.class);
      return macrosName != null ? StringUtil.unquoteString(macrosName.getText(), '\'') : null;
    }

    private static void extractParseTransforms(@NotNull ErlangAtomAttribute compileAttribute, @NotNull Set<String> parseTransforms) {
      ErlangAttrVal attrVal = compileAttribute.getAttrVal();
      if (attrVal == null) return;
      for (ErlangExpression expression : attrVal.getExpressionList()) {
        if (expression instanceof ErlangListExpression) {
          ErlangPsiImplUtil.extractParseTransforms((ErlangListExpression) expression, parseTransforms);
        }
        if (expression instanceof ErlangTupleExpression) {
          ErlangPsiImplUtil.extractParseTransforms((ErlangTupleExpression) expression, parseTransforms);
        }
      }
    }

    private enum MacroState {
      DEFINED, MAYBE_DEFINED
    }

    private enum BranchState {
      TRUE, FALSE, UNKNOWN
    }

    private static final class ConditionalBranch {
      private BranchState state;
      private boolean anyTrue;
      private boolean allFalse;

      private ConditionalBranch(@NotNull BranchState state, boolean anyTrue, boolean allFalse) {
        this.state = state;
        this.anyTrue = anyTrue;
        this.allFalse = allFalse;
      }

      @NotNull
      private static ConditionalBranch fromState(@NotNull BranchState state) {
        return switch (state) {
          case TRUE -> new ConditionalBranch(BranchState.TRUE, true, false);
          case FALSE -> new ConditionalBranch(BranchState.FALSE, false, true);
          case UNKNOWN -> new ConditionalBranch(BranchState.UNKNOWN, false, false);
        };
      }
    }

    @NotNull
    public List<String> getDependencies(@NotNull String filePath) {
      return Objects.requireNonNull(myPathsToDependenciesMap.get(filePath));
    }

    private void buildDependenciesMap(@NotNull Module module) {
      List<String> globalParseTransform = resolvePathsFromNames(getGlobalParseTransforms(module), module);
      buildDependenciesMap(module, getErlangHeaderFiles(module, false), ContainerUtil.emptyList(), false);
      buildDependenciesMap(module, getErlangHeaderFiles(module, true), ContainerUtil.emptyList(), true);
      buildDependenciesMap(module, getErlangModuleFiles(module, false), globalParseTransform, false);
      buildDependenciesMap(module, getErlangModuleFiles(module, true), globalParseTransform, true);
    }

    private void buildDependenciesMap(@NotNull Module module,
                                      @NotNull Collection<VirtualFile> erlangFiles,
                                      @NotNull List<String> globalParseTransforms,
                                      boolean isTest) {
      for (VirtualFile file : erlangFiles) {
        Set<String> dependencies = new HashSet<>();
        Set<String> parseTransforms = new HashSet<>(globalParseTransforms);
        Set<String> guessedDependencies = new HashSet<>();
        String path = getPath(file);
        if (isTest) myTestPaths.add(path);
        boolean isHeader = myHeaders.contains(path);
        ErlangFile psi = getErlangFile(file);
        if (psi != null) {
          addDeclaredDependencies(module, psi, path, dependencies, parseTransforms);
        }
        else if (isHeader) {
          // The includes of a file without Erlang PSI (e.g. above the size limit) are unknown: depend on every header that has PSI.
          for (String header : myHeaders) {
            if (!myHeadersWithoutPsi.contains(header)) guessedDependencies.add(header);
          }
        }
        else {
          // Guessed: they can close a cycle through a header that names this module as a parse transform or behaviour.
          dependencies.addAll(myHeaders);
        }
        if (!isHeader) {
          // Includes of a header without Erlang PSI can't be resolved, so every module depends on it.
          guessedDependencies.addAll(myHeadersWithoutPsi);
        }
        dependencies.addAll(globalParseTransforms);
        myPathsToVirtualFiles.put(path, file);
        myPathsToModules.put(path, module);
        myPathsToGlobalParseTransformDependenciesMap.put(path, globalParseTransforms);
        myPathsToOrderingDependenciesMap.put(path, new ArrayList<>(dependencies));
        myPathsToParseTransformDependenciesMap.put(path, new ArrayList<>(parseTransforms));
        guessedDependencies.addAll(dependencies);
        myPathsToDependenciesMap.put(path, new ArrayList<>(guessedDependencies));
      }
    }

    @Nullable
    private ErlangFile getErlangFile(@NotNull VirtualFile virtualFile) {
      PsiFile psiFile = myPsiManager.findFile(virtualFile);
      return ObjectUtils.tryCast(psiFile, ErlangFile.class);
    }

    private void addDeclaredDependencies(@NotNull Module module,
                                         @NotNull ErlangFile erlangModule,
                                         @NotNull String path,
                                         @NotNull Set<String> dependencies,
                                         @NotNull Set<String> parseTransforms) {
      for (String behaviour : getDeclaredBehaviourPaths(module, erlangModule)) {
        // erlc only warns about a module that names itself as its behaviour.
        if (!behaviour.equals(path)) dependencies.add(behaviour);
      }
      List<String> declaredParseTransforms = getDeclaredParseTransformPaths(module, erlangModule);
      parseTransforms.addAll(declaredParseTransforms);
      dependencies.addAll(declaredParseTransforms);
      dependencies.addAll(getDeclaredIncludePaths(erlangModule));
    }

    @NotNull
    private List<String> getDeclaredParseTransformPaths(@NotNull Module module, @NotNull ErlangFile erlangModule) {
      Set<String> pt = new HashSet<>();
      erlangModule.addDeclaredParseTransforms(pt);
      return resolvePathsFromNames(pt, module);
    }

    @NotNull
    private List<String> getDeclaredBehaviourPaths(@NotNull Module module, @NotNull ErlangFile erlangModule) {
      Set<String> behaviours = new HashSet<>();
      ErlangPsiImplUtil.addDeclaredBehaviourModuleNames(erlangModule, behaviours);
      return resolvePathsFromNames(behaviours, module);
    }

    @NotNull
    private List<String> resolvePathsFromNames(@NotNull Collection<String> erlangModuleNames, @NotNull Module module) {
      List<String> paths = new ArrayList<>();
      for (String erlangModuleName : erlangModuleNames) {
        paths.addAll(getPathsFromModuleName(erlangModuleName, module));
      }
      return paths;
    }

    @NotNull
    private List<String> getDeclaredIncludePaths(@NotNull ErlangFile file) {
      return ContainerUtil.mapNotNull(ErlangPsiImplUtil.getDirectlyIncludedFiles(file), erlangFile -> {
        VirtualFile file1 = erlangFile.getVirtualFile();
        String path = file1 != null ? getPath(file1) : null;
        return path != null && myHeaders.contains(path) ? path : null;
      });
    }

    @NotNull
    private List<String> getPathsFromModuleName(@NotNull String erlangModuleName, @NotNull Module module) {
      GlobalSearchScope scope = GlobalSearchScope.moduleWithDependenciesScope(module);
      List<ErlangFile> filesByName = ErlangModuleIndex.getFilesByName(myProject, erlangModuleName, scope);
      List<String> paths = new ArrayList<>(ContainerUtil.mapNotNull(filesByName, erlangFile -> {
        VirtualFile virtualFile = erlangFile.getVirtualFile();
        return virtualFile != null ? getPath(virtualFile) : null;
      }));
      for (VirtualFile file : myModulesWithoutPsi.get(erlangModuleName)) {
        if (scope.contains(file)) paths.add(getPath(file));
      }
      return paths;
    }
  }

  static class CyclicDependencyFoundException extends Exception {
    private final Map.Entry<String, String> myCyclicDependencies;

    CyclicDependencyFoundException(Map.@Nullable Entry<String, String> cyclicDependencies) {
      this.myCyclicDependencies = cyclicDependencies;
    }

    @NotNull
    public String getFirstFileInCycle() {
      if (myCyclicDependencies != null) {
        return myCyclicDependencies.getKey();
      }
      return "";
    }

    @NotNull
    public String getLastFileInCycle() {
      if (myCyclicDependencies != null) {
        return myCyclicDependencies.getValue();
      }
      return "";
    }
  }
}