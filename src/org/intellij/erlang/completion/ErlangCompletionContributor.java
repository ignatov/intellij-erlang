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

package org.intellij.erlang.completion;

import com.intellij.application.options.CodeStyle;
import com.intellij.codeInsight.completion.*;
import com.intellij.codeInsight.lookup.LookupElement;
import com.intellij.codeInsight.lookup.LookupElementBuilder;
import com.intellij.lang.ASTNode;
import com.intellij.openapi.fileTypes.FileType;
import com.intellij.openapi.module.Module;
import com.intellij.openapi.module.ModuleUtilCore;
import com.intellij.openapi.progress.ProgressManager;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.util.Condition;
import com.intellij.openapi.util.Pair;
import com.intellij.openapi.util.TextRange;
import com.intellij.openapi.util.io.FileUtil;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.openapi.vfs.VfsUtilCore;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiComment;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.formatter.FormatterUtil;
import com.intellij.psi.impl.source.tree.LeafPsiElement;
import com.intellij.psi.search.GlobalSearchScope;
import com.intellij.psi.search.ProjectScope;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.util.Function;
import com.intellij.util.ObjectUtils;
import com.intellij.util.ProcessingContext;
import com.intellij.util.containers.ContainerUtil;
import com.intellij.util.containers.JBIterable;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.ErlangTypes;
import org.intellij.erlang.formatter.settings.ErlangCodeStyleSettings;
import org.intellij.erlang.icons.ErlangIcons;
import org.intellij.erlang.index.ErlangApplicationIndex;
import org.intellij.erlang.index.ErlangAtomIndex;
import org.intellij.erlang.index.ErlangModuleIndex;
import org.intellij.erlang.macrolayer.ErlangMacroLayerCompletionContributor;
import org.intellij.erlang.parser.ErlangParserUtil;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.intellij.erlang.rebar.util.RebarConfigUtil;
import org.intellij.erlang.roots.ErlangIncludeDirectoryUtil;
import org.intellij.erlang.sdk.ErlangSystemUtil;
import org.intellij.erlang.stubs.index.ErlangBehaviourModuleIndex;
import org.intellij.erlang.types.ErlType;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import javax.swing.*;
import java.util.*;

import static com.intellij.patterns.PlatformPatterns.psiElement;
import static com.intellij.patterns.StandardPatterns.instanceOf;
import static org.intellij.erlang.psi.impl.ErlangPsiImplUtil.*;

public class ErlangCompletionContributor extends CompletionContributor {
  private static final int ATOM_PRIORITY               = 50;
  private static final int FUNCTION_NAME_ATOM_PRIORITY = -6;
  public static final int TYPE_PRIORITY               = 10;
  public static final int MODULE_FUNCTIONS_PRIORITY   = -4;
  public static final int BIF_PRIORITY                = -5;
  public static final int EXTERNAL_FUNCTIONS_PRIORITY = -7;
  public static final int KEYWORD_PRIORITY            = -10;
  private static final int MODULE_PRIORITY             = -15;

  @Override
  public void beforeCompletion(@NotNull CompletionInitializationContext context) {
    PsiFile file = context.getFile();
    if (ErlangParserUtil.isApplicationConfigFileType(file)) return;
    int startOffset = context.getStartOffset();
    PsiElement elementAt = file.findElementAt(startOffset);
    PsiElement parent = elementAt == null ? null : elementAt.getParent();
    ErlangExport export = PsiTreeUtil.getPrevSiblingOfType(parent, ErlangExport.class);
    ErlangExportTypeAttribute exportType = PsiTreeUtil.getParentOfType(elementAt, ErlangExportTypeAttribute.class);
    ErlangRecordTuple recordTuple = PsiTreeUtil.getPrevSiblingOfType(parent, ErlangRecordTuple.class);
    PsiElement previousByOffset = elementAt != null ? PsiTreeUtil.prevVisibleLeaf(elementAt) : startOffset > 0 ? file.findElementAt(startOffset - 1) : null;
    ErlangBehaviour behaviour = PsiTreeUtil.getParentOfType(elementAt, ErlangBehaviour.class);
    ErlangExportRecordAttribute exportRecord = PsiTreeUtil.getParentOfType(elementAt, ErlangExportRecordAttribute.class);
    ErlangImportRecordAttribute importRecord = PsiTreeUtil.getParentOfType(elementAt, ErlangImportRecordAttribute.class);

    ErlangCompositeElement typeParent = PsiTreeUtil.getParentOfType(elementAt, ErlangTypeSig.class, ErlangTypedRecordFields.class, ErlangTypeDefinition.class);
    if (parent instanceof ErlangExport || PsiTreeUtil.getParentOfType(parent , ErlangExportFunctions.class, false) != null
      || parent instanceof ErlangImportDirective || parent instanceof ErlangImportFunctions
      || exportType != null || export != null || exportRecord != null || importRecord != null
      || prevIsRadix(elementAt) || prevIsRecordModuleColon(previousByOffset)
      || is(previousByOffset, ErlangTypes.ERL_RADIX)
      || (previousByOffset != null && previousByOffset.getParent() instanceof ErlangRecordField
      || parent instanceof ErlangRecordTuple || recordTuple != null || parent instanceof ErlangRecordField) && !is(previousByOffset, ErlangTypes.ERL_OP_EQ)
      || typeParent != null || prevIsTypeModuleColon(previousByOffset) || isRecordFunctionCallCompletion(previousByOffset) || behaviour != null
      || prevIsFunModuleColon(previousByOffset)) {
      context.setDummyIdentifier("a");
    }
  }

  private static boolean isRecordFunctionCallCompletion(@Nullable PsiElement previousByOffset) {
    PsiElement prevSibling = previousByOffset != null ? previousByOffset.getPrevSibling() : null;
    if (prevSibling == null) return false;
    return is(previousByOffset, ErlangTypes.ERL_COMMA) && inIsRecord(0).accepts(prevSibling, new ProcessingContext());
  }

  private static boolean isModuleQualifiedType(@Nullable PsiElement element) {
    return element instanceof ErlangTypeRef && PsiTreeUtil.getPrevSiblingOfType(element, ErlangModuleRef.class) != null;
  }

  private static boolean isModuleQualifiedFunctionWithArity(@Nullable PsiElement element) {
    return element instanceof ErlangFunctionWithArity && PsiTreeUtil.getPrevSiblingOfType(element, ErlangModuleRef.class) != null;
  }

  // fun module:<caret> parses as fun module:Var/N with the upper-case dummy identifier
  // the original file is error-recovered there, so decide from leaves: fun, then atom, 'atom' or ?MACRO, then the colon
  private static boolean prevIsFunModuleColon(@Nullable PsiElement previousByOffset) {
    if (!is(previousByOffset, ErlangTypes.ERL_COLON)) return false;
    PsiElement module = PsiTreeUtil.prevVisibleLeaf(previousByOffset);
    if (is(module, ErlangTypes.ERL_SINGLE_QUOTE)) {
      PsiElement name = PsiTreeUtil.prevVisibleLeaf(module);
      if (!is(name, ErlangTypes.ERL_ATOM_NAME)) return false;
      module = PsiTreeUtil.prevVisibleLeaf(name);
      if (!is(module, ErlangTypes.ERL_SINGLE_QUOTE)) return false;
    }
    else if (is(module, ErlangTypes.ERL_ATOM_NAME) || is(module, ErlangTypes.ERL_VAR)) {
      PsiElement qMark = PsiTreeUtil.prevVisibleLeaf(module);
      if (is(qMark, ErlangTypes.ERL_QMARK)) module = qMark;
      else if (is(module, ErlangTypes.ERL_VAR)) return false;
    }
    else {
      return false;
    }
    return is(PsiTreeUtil.prevVisibleLeaf(module), ErlangTypes.ERL_FUN);
  }

  private static boolean prevIsTypeModuleColon(@Nullable PsiElement previousByOffset) {
    if (!is(previousByOffset, ErlangTypes.ERL_COLON)) return false;
    PsiElement moduleName = PsiTreeUtil.prevVisibleLeaf(previousByOffset);
    // A broken type, such as a tuple, is rolled back, so look further back for the start of the type
    for (PsiElement leaf = moduleName != null ? PsiTreeUtil.prevVisibleLeaf(moduleName) : null;
         leaf != null && !is(leaf, ErlangTypes.ERL_DOT) && !is(leaf, ErlangTypes.ERL_OP_EQ);
         leaf = PsiTreeUtil.prevVisibleLeaf(leaf)) {
      if (is(leaf, ErlangTypes.ERL_COLON_COLON)
          || PsiTreeUtil.getParentOfType(leaf, ErlangTypeSig.class, ErlangTypedRecordFields.class, ErlangTypeDefinition.class) != null) {
        return true;
      }
    }
    return false;
  }

  private static boolean prevIsRecordModuleColon(@Nullable PsiElement previousByOffset) {
    if (!is(previousByOffset, ErlangTypes.ERL_COLON)) return false;
    PsiElement atomName = PsiTreeUtil.prevVisibleLeaf(previousByOffset);
    PsiElement radix = atomName != null ? PsiTreeUtil.prevVisibleLeaf(atomName) : null;
    return is(radix, ErlangTypes.ERL_RADIX);
  }

  public ErlangCompletionContributor() {
    extend(CompletionType.BASIC, psiElement().inFile(instanceOf(ErlangFile.class)), new CompletionProvider<>() {
      @Override
      protected void addCompletions(@NotNull CompletionParameters parameters,
                                    @NotNull ProcessingContext context,
                                    @NotNull CompletionResultSet result) {
        PsiElement position = parameters.getPosition();
        PsiFile file = position.getContainingFile();
        if (ErlangParserUtil.isApplicationConfigFileType(file)) return;

        boolean inConsole = ErlangParserUtil.isConsole(file);
        PsiElement parent = position.getParent();
        if (parent instanceof ErlangAtom) {
          // This assignment makes the code below work the same way as it did before ErlangAtom stopped being a leaf element.
          parent = parent.getParent();
        }
        PsiElement grandPa = parent.getParent();
        // the macro layer may run this provider at a position in its expanded text: the real original position
        PsiElement originalPosition = ErlangMacroLayerCompletionContributor.originalPosition(parameters);
        PsiElement originalParent = originalPosition != null ? originalPosition.getParent() : null;

        if (originalParent instanceof ErlangIncludeString && originalPosition instanceof LeafPsiElement &&
            ErlangTypes.ERL_STRING == ((LeafPsiElement) originalPosition).getElementType()) {
          int pathStart = ((LeafPsiElement) originalPosition).getStartOffset() + 1;
          int caretOffset = ErlangMacroLayerCompletionContributor.originalOffset(parameters);
          // the caret is before the opening quote: nothing to complete there
          if (caretOffset < pathStart) return;
          String includeText = new TextRange(pathStart, caretOffset).substring(file.getText());
          if (grandPa instanceof ErlangInclude) {
            result.addAllElements(getModulePathLookupElements(file, includeText));
          }
          else if (grandPa instanceof ErlangIncludeLib) {
            result.addAllElements(getLibPathLookupElements(file, includeText));
          }
        }

        if (originalParent instanceof ErlangStringLiteral || originalPosition instanceof PsiComment) return;

        if (grandPa instanceof ErlangType && PsiTreeUtil.getParentOfType(position, ErlangExportTypeAttribute.class) == null) {
          result.addAllElements(getTypeLookupElements(file, true, false, false));
        }

        ErlangRecordRef recordRef = PsiTreeUtil.getParentOfType(originalPosition, ErlangRecordRef.class);
        if (recordRef != null || originalParent instanceof ErlangRecordExpression || prevIsRadix(originalPosition) || prevIsRadix(grandPa)) {
          result.addAllElements(recordRef != null ? getRecordLookupElements(recordRef) : getRecordLookupElements(file));
        }
        else if (grandPa instanceof ErlangExportFunction && file instanceof ErlangFile) {
          result.addAllElements(createFunctionLookupElements(((ErlangFile) file).getFunctions(), true));
        }
        else {
          ErlangColonQualifiedExpression colonQualified = PsiTreeUtil.getParentOfType(position, ErlangColonQualifiedExpression.class);
          if (colonQualified != null && (PsiTreeUtil.getParentOfType(position, ErlangClauseBody.class) != null || inConsole)) {
            ErlangQAtom moduleAtom = getQAtom(colonQualified);

            result.addAllElements(getFunctionLookupElements(file, false, moduleAtom));

            // when completing at my_module:<caret>, ... the cursor is actually located at comma and not at the colon qualified expression
            ErlangColonQualifiedExpression originalColonQExpr = PsiTreeUtil.getParentOfType(originalPosition, ErlangColonQualifiedExpression.class);
            String moduleName = moduleAtom != null ? getQualifierModuleName(moduleAtom) : null;
            String prefix = originalColonQExpr != null ?
                            StringUtil.first(originalColonQExpr.getText(), ErlangMacroLayerCompletionContributor.originalOffset(parameters) - originalColonQExpr.getTextOffset(), false) :
                            moduleAtom != null ? getName(moduleAtom) + ":" : null;
            (StringUtil.isEmpty(prefix) ? result : result.withPrefixMatcher(result.getPrefixMatcher().cloneWithPrefix(prefix)))
              .addAllElements(getAllExportedFunctionsWithModuleLookupElements(file.getProject(), false, moduleName));
          }
          else if (grandPa instanceof ErlangRecordField || grandPa instanceof ErlangRecordTuple) {
            Pair<List<ErlangTypedExpr>, List<ErlangQAtom>> recordFields = getRecordFields(grandPa);
            final boolean withoutEq = is(grandPa.getFirstChild(), ErlangTypes.ERL_DOT);
            result.addAllElements(ContainerUtil.map(recordFields.first, e -> createFieldLookupElement(e.getProject(), e.getName(), withoutEq)));
            result.addAllElements(ContainerUtil.map(recordFields.second, a -> createFieldLookupElement(a.getProject(), a.getText(), withoutEq)));
            return;
          }
          else if (grandPa instanceof ErlangMacros) {
            return;
          }
          else if (PsiTreeUtil.getParentOfType(position, ErlangExport.class) == null && !isModuleQualifiedType(grandPa)
                   && !isModuleQualifiedFunctionWithArity(grandPa)) {
            boolean inside = PsiTreeUtil.getParentOfType(position, ErlangClauseBody.class, ErlangFunTypeSigs.class, ErlangTypeRef.class) != null;
            boolean insideImport = PsiTreeUtil.getParentOfType(position, ErlangImportDirective.class, ErlangImportFunctions.class) instanceof ErlangImportDirective;
            boolean insideBehaviour = PsiTreeUtil.getParentOfType(position, ErlangBehaviour.class) != null;
            if (inside || inConsole && !isDot(position) || insideImport) {
              boolean withColon = !insideImport && null == PsiTreeUtil.getParentOfType(position, ErlangFunctionCallExpression.class, false);
              suggestModules(result, position, withColon);
            }
            else if (insideBehaviour) {
              suggestBehaviours(result, position);
            }
          }
          Set<String> functionNames = new HashSet<>();
          if (colonQualified == null
              && grandPa instanceof ErlangExpression
              && (inFunction(position) || inConsole || PsiTreeUtil.getParentOfType(position, ErlangTypedRecordFields.class) != null)) {
            List<LookupElement> functions = getFunctionLookupElements(file, false, null);
            for (LookupElement function : functions) {
              functionNames.add(function.getLookupString());
            }
            result.addAllElements(functions);
            result.addAllElements(getAllExportedFunctionsWithModuleLookupElements(file.getProject(), false, null));
          }

          int invocationCount = parameters.getInvocationCount();
          boolean moduleScope = invocationCount > 0 && invocationCount % 2 == 0;
          boolean moduleWithDeps = invocationCount > 0 && invocationCount % 3 == 0;

          if (moduleScope || moduleWithDeps) {
            Project project = file.getProject();

            Module module = ModuleUtilCore.findModuleForPsiElement(position);
            GlobalSearchScope scope = module != null && moduleScope ? GlobalSearchScope.moduleScope(module) : ProjectScope.getProjectScope(project);

            Collection<String> names = ErlangAtomIndex.getNames(project, scope);
            String typedAtom = atomOnlyAtCaret(parameters, scope);
            for (String name : names) {
              if (name.equals(typedAtom)) continue;
              result.addElement(PrioritizedLookupElement.withPriority(
                LookupElementBuilder.create(name).withLookupString(name.toLowerCase()).withIcon(ErlangIcons.ATOM),
                functionNames.contains(name) ? FUNCTION_NAME_ATOM_PRIORITY : ATOM_PRIORITY));
            }
          }
        }

        // fun foo/n
        if (!(parent instanceof ErlangRecordExpression) && grandPa instanceof ErlangFunctionWithArityVariables) {
          result.addAllElements(ErlangPsiImplUtil.getFunctionLookupElements(file, true, null));
        }
      }

      // the atom being typed is in the index too, as the text of the file holds it; offer it only if it occurs elsewhere
      @Nullable
      private static String atomOnlyAtCaret(@NotNull CompletionParameters parameters, @NotNull GlobalSearchScope scope) {
        PsiFile original = parameters.getOriginalFile();
        int offset = ErlangMacroLayerCompletionContributor.originalOffset(parameters);
        ErlangQAtom atomAtCaret = null;
        for (int o : new int[]{offset, offset - 1}) {
          ErlangQAtom qAtom = o >= 0 ? PsiTreeUtil.getParentOfType(original.findElementAt(o), ErlangQAtom.class) : null;
          if (qAtom != null && standaloneAtom(qAtom)) {
            atomAtCaret = qAtom;
            break;
          }
        }
        if (atomAtCaret == null) return null;
        String name = atomAtCaret.getText();
        ErlangQAtom caretAtom = atomAtCaret;
        boolean elsewhereInFile = !PsiTreeUtil.processElements(original, ErlangQAtom.class,
          a -> a == caretAtom || !standaloneAtom(a) || !name.equals(a.getText()));
        if (elsewhereInFile) return null;
        VirtualFile originalFile = original.getVirtualFile();
        for (VirtualFile f : ErlangAtomIndex.getContainingFiles(name, scope)) {
          if (!f.equals(originalFile)) return null;
        }
        return name;
      }

      private static boolean isDot(@NotNull PsiElement position) {
        PsiElement dot = PsiTreeUtil.prevVisibleLeaf(position);
        return dot != null && dot.getNode().getElementType() == ErlangTypes.ERL_DOT;
      }
    });
    extend(CompletionType.SMART, psiElement().inside(true, psiElement(ErlangArgumentList.class)), new CompletionProvider<>() {
      @Override
      protected void addCompletions(@NotNull CompletionParameters parameters,
                                    @NotNull ProcessingContext context,
                                    @NotNull CompletionResultSet result) {
        PsiElement position = parameters.getPosition();
        Set<ErlType> expectedTypes = ErlangCompletionUtil.expectedArgumentTypes(position);

        if (expectedTypes.isEmpty()) return;

        List<LookupElement> functionLookupElements = getFunctionLookupElements(position.getContainingFile(), false, null);

        for (LookupElement lookupElement : functionLookupElements) {
          ErlangFunction function = ObjectUtils.tryCast(lookupElement.getPsiElement(), ErlangFunction.class);
          ErlType type = function != null ? ErlType.calculateFunctionType(function) : null;

          if (type != null && ErlangCompletionUtil.containsType(expectedTypes, type)) {
            result.addElement(lookupElement);
          }
        }
      }
    });
  }

  private static LookupElement createFieldLookupElement(@NotNull Project project, @NotNull String text, boolean withoutEq) {
    String maybeQuotedText = ErlangPsiImplUtil.needQuotation(text)
                             ? "'" + text + "'"
                             : text;
    return LookupElementBuilder.create(maybeQuotedText)
                               .withIcon(ErlangIcons.FIELD)
                               .withInsertHandler(withoutEq ? null : equalsInsertHandler(project));
  }

  @NotNull
  private static SingleCharInsertHandler equalsInsertHandler(@NotNull Project project) {
    return new SingleCharInsertHandler('=', CodeStyle.getSettings(project).getCustomSettings(ErlangCodeStyleSettings.class).SPACE_AROUND_EQ_IN_RECORDS);
  }

  @NotNull
  private static List<LookupElement> getLibPathLookupElements(@NotNull PsiFile file, @NotNull final String includeText) {
    if (FileUtil.isAbsolute(includeText)) return Collections.emptyList();

    final VirtualFile virtualFile = file.getOriginalFile().getVirtualFile();
    List<LookupElement> result = new ArrayList<>();
    List<String> split = StringUtil.split(includeText, "/");
    if (split.isEmpty()) {
      split = Collections.singletonList("");
    }

    String appName = split.getFirst();
    String pathSeparator = includeText.endsWith("/") ? "/" : "";
    String libRelativePath = split.size() > 1 ? StringUtil.join(split.subList(1, split.size()), "/") + pathSeparator : "";
    boolean completingAppName = split.size() == 1 && !includeText.endsWith("/");
    List<VirtualFile> appDirs = getApplicationDirectories(file.getProject(), appName, !completingAppName);
    List<VirtualFile> matchingFiles = new ArrayList<>();

    for (VirtualFile appRoot : appDirs) {
      final String appFullName = appRoot != null ? appRoot.getName() : null;
      String appShortName = appFullName != null ? getAppShortName(appFullName) : null;
      if (appRoot == null) continue;
      if (completingAppName) {
        result.add(getDefaultPathLookupElementBuilder(includeText, appRoot, appShortName)
          .withPresentableText(appShortName + "/")
          .withTypeText("in " + appFullName, true));
        continue;
      }
      addMatchingFiles(appRoot, libRelativePath, matchingFiles);
      result.addAll(ContainerUtil.mapNotNull(matchingFiles, (Function<VirtualFile, LookupElement>) f -> f.equals(virtualFile) ? null : getDefaultPathLookupElementBuilder(includeText, f, null).withTypeText("in " + appFullName, true)));
      matchingFiles.clear();
    }
    result.addAll(getModulePathLookupElements(file, includeText));
    return result;
  }

  @NotNull
  private static List<VirtualFile> getApplicationDirectories(@NotNull Project project, @NotNull final String appName, boolean nameIsComplete) {
    GlobalSearchScope searchScope = GlobalSearchScope.allScope(project);
    if (nameIsComplete) {
      return ContainerUtil.createMaybeSingletonList(ErlangApplicationIndex.getApplicationDirectoryByName(appName, searchScope));
    }
    return ContainerUtil.filter(ErlangApplicationIndex.getAllApplicationDirectories(project, searchScope), virtualFile -> virtualFile != null && virtualFile.getName().startsWith(appName));
  }

  @NotNull
  private static String getAppShortName(@NotNull String appFullName) {
    int dashIdx = appFullName.indexOf('-');
    return dashIdx != -1 ? appFullName.substring(0, dashIdx) : appFullName;
  }

  @NotNull
  private static List<LookupElement> getModulePathLookupElements(@NotNull PsiFile file, @NotNull String includeText) {
    VirtualFile includeOwner = file.getOriginalFile().getVirtualFile();
    VirtualFile parentFile = includeOwner != null ? includeOwner.getParent() : null;
    List<LookupElement> result = new ArrayList<>();
    if (FileUtil.isAbsolute(includeText)) return result;
    //search in this module's directory
    result.addAll(getModulePathLookupElements(parentFile, includeOwner, includeText));
    //search in include directories
    Module module = ModuleUtilCore.findModuleForPsiElement(file);
    for (VirtualFile includeDir : ErlangIncludeDirectoryUtil.getIncludeDirectories(module)) {
      result.addAll(getModulePathLookupElements(includeDir, includeOwner, includeText));
    }
    if (ErlangSystemUtil.isSmallIde()) {
      VirtualFile otpAppRoot = getContainingOtpAppRoot(file.getProject(), includeOwner);
      VirtualFile otpIncludeDirectory = otpAppRoot != null ? otpAppRoot.findChild("include") : null;
      result.addAll(getModulePathLookupElements(otpIncludeDirectory, includeOwner, includeText));
      ErlangFile rebarConfigPsi = RebarConfigUtil.getRebarConfig(file.getProject(), otpAppRoot);
      if (rebarConfigPsi != null && otpAppRoot != null) {
        for (String relativeIncludePath : ContainerUtil.reverse(RebarConfigUtil.getIncludePaths(rebarConfigPsi))) {
          VirtualFile includePath = VfsUtilCore.findRelativeFile(relativeIncludePath, otpAppRoot);
          result.addAll(getModulePathLookupElements(includePath, includeOwner, includeText));
        }
      }
    }
    return result;
  }

  @NotNull
  private static List<LookupElement> getModulePathLookupElements(@Nullable VirtualFile includeDir, @Nullable final VirtualFile includeOwner, @NotNull final String includeText) {
    if (includeDir == null || !includeDir.isDirectory()) return ContainerUtil.emptyList();
    List<VirtualFile> matchingFiles = new ArrayList<>();
    addMatchingFiles(includeDir, includeText, matchingFiles);
    return ContainerUtil.mapNotNull(matchingFiles, f -> f.equals(includeOwner) ? null : getDefaultPathLookupElementBuilder(includeText, f, null));
  }

  private static LookupElementBuilder getDefaultPathLookupElementBuilder(@NotNull String includeText, @NotNull VirtualFile lookedUpFile, @Nullable String appName) {
    String slash = lookedUpFile.isDirectory() ? "/" : "";
    Icon icon = lookedUpFile.isDirectory() ? ErlangIcons.MODULE : lookedUpFile.getFileType().getIcon();
    return LookupElementBuilder.create(getCompletedString(includeText, lookedUpFile, appName))
                               .withPresentableText(lookedUpFile.getName() + slash)
                               .withIcon(icon)
                               .withInsertHandler(new RunCompletionInsertHandler());
  }

  @NotNull
  private static String getCompletedString(@NotNull String beforeCompletion, @NotNull VirtualFile lookedUpFile, @Nullable String appName) {
    String prefixPath = beforeCompletion.substring(0, beforeCompletion.lastIndexOf('/') + 1);
    String completion = appName == null ? lookedUpFile.getName() : appName;
    String pathSeparator = appName != null || lookedUpFile.isDirectory() ? "/" : "";
    return prefixPath + completion + pathSeparator;
  }

  private static void addMatchingFiles(VirtualFile searchRoot, @NotNull String includeText, @NotNull List<VirtualFile> result) {
    String[] split = includeText.split("/");
    if (split.length == 0) return;

    int joinEndIndex = includeText.endsWith("/") ? split.length : split.length - 1;
    final String childPrefix = joinEndIndex == split.length ? "" : split[split.length - 1];
    VirtualFile directory = VfsUtilCore.findRelativeFile(StringUtil.join(split, 0, joinEndIndex, "/"), searchRoot);
    VirtualFile[] children = directory != null ? directory.getChildren() : null;
    if (children == null) return;

    JBIterable
      .of(children)
      .filter(new Condition<>() {
        @Override
        public boolean value(VirtualFile child) {
          return child.getName().startsWith(childPrefix) && (child.isDirectory() || canBeIncluded(child));
        }

        private static boolean canBeIncluded(@NotNull VirtualFile file) {
          FileType type = file.getFileType();
          return type == ErlangFileType.HEADER ||
                 type == ErlangFileType.MODULE;
        }
      })
      .addAllTo(result);
  }

  private static boolean prevIsRadix(@Nullable PsiElement element) {
    if (element == null) return false;
    ASTNode prev = FormatterUtil.getPreviousNonWhitespaceSibling(element.getNode());
    return prev != null && prev.getElementType() == ErlangTypes.ERL_RADIX;
  }

  private static void suggestModules(@NotNull CompletionResultSet result, @NotNull PsiElement position, boolean withColon) {
    Project project = position.getProject();

    GlobalSearchScope scope = GlobalSearchScope.allScope(project);
    Collection<String> names = ErlangModuleIndex.getNames(project);
    for (String name : names) {
      ProgressManager.checkCanceled();
      if (!result.getPrefixMatcher().prefixMatches(name)) continue;
      if (ErlangModuleIndex.getVirtualFilesByName(project, name, scope).isEmpty()) continue;
      result.addElement(
        PrioritizedLookupElement.withPriority(
          LookupElementBuilder.create(name)
            .withIcon(ErlangIcons.MODULE)
            .withInsertHandler(new QuoteInsertHandler.ModuleInsertHandler(name, withColon)),
          MODULE_PRIORITY));
    }
  }

  private static void suggestBehaviours(@NotNull CompletionResultSet result, @NotNull PsiElement position) {
    Project project = position.getProject();
    Collection<ErlangModule> modules = ErlangBehaviourModuleIndex.getModules(project,
                                                                             GlobalSearchScope.allScope(project));
    for (ErlangModule module : modules) {
      QuoteInsertHandler.ModuleInsertHandler handler =
        new QuoteInsertHandler.ModuleInsertHandler(module.getName(), false);
      result.addElement(
        PrioritizedLookupElement.withPriority(
          LookupElementBuilder.create(module)
                              .withIcon(ErlangIcons.MODULE)
                              .withInsertHandler(handler),
          MODULE_PRIORITY));
    }
  }

  private static class RunCompletionInsertHandler implements InsertHandler<LookupElement> {
    @Override
    public void handleInsert(@NotNull final InsertionContext context, @NotNull LookupElement item) {
      if (item.getLookupString().endsWith("/"))
        context.setLaterRunnable(() -> new CodeCompletionHandlerBase(CompletionType.BASIC).invokeCompletion(context.getProject(), context.getEditor()));
    }
  }
}
