/*
 * Copyright 2012-2019 Sergey Ignatov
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

package org.intellij.erlang.psi.impl;

import com.intellij.codeInsight.completion.BasicInsertHandler;
import com.intellij.codeInsight.completion.InsertHandler;
import com.intellij.codeInsight.completion.InsertionContext;
import com.intellij.codeInsight.completion.PrioritizedLookupElement;
import com.intellij.codeInsight.completion.util.ParenthesesInsertHandler;
import com.intellij.codeInsight.lookup.LookupElement;
import com.intellij.codeInsight.lookup.LookupElementBuilder;
import com.intellij.execution.console.LanguageConsoleImpl;
import com.intellij.lang.ASTNode;
import com.intellij.navigation.ItemPresentation;
import com.intellij.openapi.editor.Document;
import com.intellij.openapi.editor.Editor;
import com.intellij.openapi.module.Module;
import com.intellij.openapi.module.ModuleUtilCore;
import com.intellij.openapi.progress.ProgressManager;
import com.intellij.openapi.project.DumbService;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.util.*;
import com.intellij.openapi.util.io.FileUtilRt;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.openapi.vfs.VfsUtilCore;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.patterns.PatternCondition;
import com.intellij.patterns.PsiElementPattern;
import com.intellij.psi.*;
import com.intellij.psi.formatter.FormatterUtil;
import com.intellij.psi.impl.ResolveScopeManager;
import com.intellij.psi.impl.source.resolve.reference.ReferenceProvidersRegistry;
import com.intellij.psi.impl.source.resolve.reference.impl.PsiMultiReference;
import com.intellij.psi.scope.PsiScopeProcessor;
import com.intellij.psi.search.GlobalSearchScope;
import com.intellij.psi.search.LocalSearchScope;
import com.intellij.psi.search.SearchScope;
import com.intellij.psi.search.searches.ReferencesSearch;
import com.intellij.psi.stubs.NamedStubBase;
import com.intellij.psi.tree.IElementType;
import com.intellij.psi.util.CachedValueProvider;
import com.intellij.psi.util.CachedValuesManager;
import com.intellij.psi.util.PsiModificationTracker;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.util.*;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.ErlangParserDefinition;
import org.intellij.erlang.ErlangStringLiteralEscaper;
import org.intellij.erlang.ErlangTypes;
import org.intellij.erlang.bif.ErlangBifDescriptor;
import org.intellij.erlang.bif.ErlangBifTable;
import org.intellij.erlang.completion.ErlangCompletionContributor;
import org.intellij.erlang.completion.QuoteInsertHandler;
import org.intellij.erlang.icons.ErlangIcons;
import org.intellij.erlang.index.ErlangApplicationIndex;
import org.intellij.erlang.index.ErlangModuleIndex;
import org.intellij.erlang.macrolayer.ErlangMacroLayer;
import org.intellij.erlang.parser.ErlangParserUtil;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.rebar.util.RebarConfigUtil;
import org.intellij.erlang.roots.ErlangIncludeDirectoryUtil;
import org.intellij.erlang.runconfig.ErlangRunningState;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.sdk.ErlangSystemUtil;
import org.intellij.erlang.stubs.*;
import org.jetbrains.annotations.Contract;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import javax.swing.*;
import java.io.File;
import java.util.*;
import java.util.concurrent.ConcurrentHashMap;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static com.intellij.patterns.PlatformPatterns.psiElement;

public class ErlangPsiImplUtil {
  public static final Set<String> KNOWN_MACROS = Set.of("MODULE", "MODULE_STRING", "FILE", "LINE", "MACHINE", "BEAM", "FUNCTION_NAME", "FUNCTION_ARITY", "OTP_RELEASE");
  // ?BEAM is left out: offering it would change the completion that the macro layer off tests compare with master
  private static final Set<String> COMPLETION_MACROS = Set.of("MODULE", "MODULE_STRING", "FILE", "LINE", "MACHINE", "FUNCTION_NAME", "FUNCTION_ARITY", "OTP_RELEASE");
  private static final Set<String> PREDEFINED_MACROS_WITHOUT_PARAMETERS = Set.of(
    "MODULE", "MODULE_STRING", "FILE", "LINE", "MACHINE", "BEAM", "FUNCTION_NAME", "FUNCTION_ARITY", "OTP_RELEASE");
  public static final Set<String> BUILT_IN_TYPES = Set.of(
    "any", "arity", "atom", "binary", "bitstring", "boolean", "byte", "char", "dynamic", "float", "function",
    "identifier", "integer", "iodata", "iolist", "list", "map", "maybe_improper_list", "mfa", "module", "neg_integer",
    "nil", "no_return", "node", "non_neg_integer", "none", "nonempty_binary", "nonempty_bitstring",
    "nonempty_improper_list", "nonempty_list", "nonempty_maybe_improper_list", "nonempty_string", "number", "pid",
    "port", "pos_integer", "reference", "string", "term", "timeout", "tuple"
  );
  // the built-in types that are not only of arity 0, see erl_internal:is_type/2
  private static final Map<String, List<Integer>> BUILT_IN_TYPE_ARITIES = Map.of(
    "list", List.of(0, 1), "maybe_improper_list", List.of(0, 2), "nonempty_improper_list", List.of(2),
    "nonempty_list", List.of(0, 1), "nonempty_maybe_improper_list", List.of(0, 2)
  );
  public static final Key<LanguageConsoleImpl> ERLANG_CONSOLE = Key.create("ERLANG_CONSOLE");

  @NotNull
  private static final Pattern ATOM_PATTERN = Pattern.compile("[a-z][a-zA-Z_@0-9]*");
  // erl_scan reserved words; maybe and else are reserved from OTP 25, quoting them is valid on every release
  private static final Set<String> RESERVED_WORDS = Set.of(
    "after", "and", "andalso", "band", "begin", "bnot", "bor", "bsl", "bsr", "bxor", "case", "catch", "cond", "div",
    "else", "end", "fun", "if", "let", "maybe", "not", "of", "or", "orelse", "receive", "rem", "try", "when", "xor"
  );
  private static final Pattern DECIMAL_WITH_SEPARATORS = Pattern.compile("[0-9]+(_[0-9]+)*");
  @NotNull
  private static final Pattern QUOTED_ATOM_NAME = Pattern.compile("(\\\\\\^.|\\\\.|[^'])*"); //see https://github.com/rvirding/leex/blob/master/examples/erlang_scan.xrl

  private ErlangPsiImplUtil() {
  }

  @SuppressWarnings("UnusedParameters")
  public static boolean processDeclarations(@NotNull ErlangQVar o, @NotNull PsiScopeProcessor processor, @NotNull ResolveState state, PsiElement lastParent, @NotNull PsiElement place) {
    return processor.execute(o, state);
  }

  @NotNull
  public static PsiReference getReference(@NotNull ErlangQVar o) {
    return new ErlangVariableReferenceImpl(o, TextRange.from(0, o.getTextLength()));
  }

  @Nullable
  public static PsiReference getReference(@NotNull ErlangQAtom o) { // todo: use multi reference
    PsiReference[] referencesFromProviders = ReferenceProvidersRegistry.getReferencesFromProviders(o);
    PsiReference atomReference = createAtomReference(o);
    PsiReference[] psiReferences = atomReference == null ? referencesFromProviders : ArrayUtil.append(referencesFromProviders, atomReference);
    if (psiReferences.length == 0) return null;
    return new PsiMultiReference(psiReferences, o);
  }

  @Nullable
  private static PsiReference createAtomReference(@NotNull final ErlangQAtom o) {
    if (!standaloneAtom(o)) return null;
    return new PsiPolyVariantReferenceBase<>(o, TextRange.create(0, o.getTextLength())) {
      @NotNull
      @Override
      public ResolveResult @NotNull [] multiResolve(boolean b) {
        return new ResolveResult[]{};
      }

      @Override
      public boolean isReferenceTo(@NotNull PsiElement element) {
        // an atom in a -define body names the type that the macro's uses make of it: ?N() with -define(N, foo) (#1990)
        if (element instanceof ErlangTypeDefinition) return ErlangMacroLayer.isReferenceThroughMacroUses(this, element);
        // the name of a typed record field (#933) is a record field, not a plain atom
        return element instanceof ErlangQAtom && !isTypedRecordFieldName((ErlangQAtom) element) &&
               standaloneAtom(o) && Objects.equals(element.getText(), getElement().getText());
      }

      @Override
      public PsiElement handleElementRename(@NotNull String newName) throws IncorrectOperationException {
        renameQAtom(o, newName);
        return getElement();
      }

      @NotNull
      @Override
      public Object @NotNull [] getVariants() { // todo
        return ArrayUtil.EMPTY_OBJECT_ARRAY;
      }
    };
  }

  /**
   * True for the name of a typed record field (#933): the name of a field in a macro body or in a record definition,
   * or the whole body of a macro that names a typed field ({@code -define(NAME, id).} with {@code ?NAME = 1 :: integer()}
   * in a record definition or in a typed macro body).
   */
  private static boolean isTypedRecordFieldName(@NotNull ErlangQAtom atom) {
    PsiElement parent = atom.getParent();
    if (parent instanceof ErlangTypedExpr) return true;
    if (!(parent instanceof ErlangMaxExpression) || !(parent.getParent() instanceof ErlangMacrosBody body)) return false;
    if (body.getExpressionList().size() != 1 || !(body.getParent() instanceof ErlangMacrosDefinition definition)) return false;
    return CachedValuesManager.getCachedValue(definition, () -> CachedValueProvider.Result.create(
      isUsedAsTypedRecordFieldName(definition), PsiModificationTracker.MODIFICATION_COUNT));
  }

  private static boolean isUsedAsTypedRecordFieldName(@NotNull ErlangMacrosDefinition definition) {
    return !ReferencesSearch.search(definition).forEach(reference -> {
      ErlangMacros macros = PsiTreeUtil.getParentOfType(reference.getElement(), ErlangMacros.class, false);
      PsiElement qAtom = macros != null ? macros.getParent() : null;
      PsiElement typedExpr = qAtom instanceof ErlangQAtom ? qAtom.getParent() : null;
      return !(typedExpr instanceof ErlangTypedExpr) ||
             ((ErlangTypedExpr) typedExpr).getColonColon() == null && !(typedExpr.getParent() instanceof ErlangMacrosBody);
    });
  }

  public static boolean standaloneAtom(@NotNull ErlangQAtom o) {
    if (o.getAtom() == null) return false;
    PsiElement parent = o.getParent();
    return parent instanceof ErlangMaxExpression || parent instanceof ErlangAtomWithArityExpression ||
      (parent instanceof ErlangTypeRef || parent instanceof ErlangBitType) && !FormatterUtil.isFollowedBy(parent.getNode(), ErlangTypes.ERL_PAR_LEFT);
  }

  @NotNull
  public static Pair<List<ErlangTypedExpr>, List<ErlangQAtom>> getRecordFields(PsiElement element) {
    List<ErlangTypedExpr> result = new SmartList<>();
    List<ErlangQAtom> atoms = new SmartList<>();
    PsiElement parent = element.getParent();
    ErlangRecordExpression recordExpression = parent instanceof ErlangFieldType ? null : PsiTreeUtil.getParentOfType(element, ErlangRecordExpression.class);
    ErlangRecordRef recordTypeRef = parent instanceof ErlangFieldType ? PsiTreeUtil.getChildOfType(parent.getParent(), ErlangRecordRef.class) : null;
    PsiReference reference = recordExpression != null ? recordExpression.getReferenceInternal() :
                             recordTypeRef != null ? recordTypeRef.getReference() : null;
    PsiElement resolve = reference != null ? reference.resolve() : null;

    if (resolve == null && recordExpression != null) {
      ErlangMacros macros = recordExpression.getMacros();
      PsiReference macrosReference = macros != null ? macros.getReference() : null;
      PsiElement macroDefinition = ErlangMacroResolve.firstTarget(macrosReference);
      if (macroDefinition instanceof ErlangMacrosDefinition) {
        ErlangMacrosBody body = ((ErlangMacrosDefinition) macroDefinition).getMacrosBody();
        final Ref<ErlangRecordRef> ref = Ref.create();
        if (body != null) {
          body.accept(new ErlangRecursiveVisitor() {
            @Override
            public void visitRecordRef(@NotNull ErlangRecordRef o) {
              ref.setIfNull(o);
            }
          });
        }

        if (!ref.isNull()) {
          PsiReference r = ref.get().getReference();
          PsiElement rr = r.resolve();
          if (rr instanceof ErlangRecordDefinition) {
            resolve = rr;
          }
        }
      }
    }

    if (resolve instanceof ErlangRecordDefinition) {
      ErlangTypedRecordFields typedRecordFields = ((ErlangRecordDefinition) resolve).getTypedRecordFields();
      if (typedRecordFields != null) {
        for (ErlangTypedExpr e : typedRecordFields.getTypedExprList()) {
          ErlangMacros macros = e.getQAtom().getMacros();
          if (macros == null) {
            result.add(e);
          }
          else {
            processRecordFields(macros, atoms);
          }
        }
        for (ErlangGenericFunctionCallExpression gc : typedRecordFields.getGenericFunctionCallExpressionList()) {
          ErlangQAtom qAtom = ContainerUtil.getFirstItem(gc.getQAtomList());
          ErlangMacros macros = qAtom == null ? null : qAtom.getMacros();
          if (macros != null) {
            processRecordFields(macros, atoms);
          }
        }
      }
    }

    return Pair.create(result, atoms);
  }

   // for #149: Nitrogen support
  private static void processRecordFields(@NotNull ErlangMacros macros, @NotNull List<ErlangQAtom> atoms) {
    processRecordFields(macros, atoms, new HashSet<>());
  }

  private static void processRecordFields(@NotNull ErlangMacros macros,
                                          @NotNull List<ErlangQAtom> atoms,
                                          @NotNull Set<ErlangMacrosDefinition> visited) {
    PsiReference psiReference = macros.getReference();
    PsiElement macrosDefinition = ErlangMacroResolve.firstTarget(psiReference);
    if (macrosDefinition instanceof ErlangMacrosDefinition && visited.add((ErlangMacrosDefinition) macrosDefinition)) {
      ErlangMacrosBody macrosBody = ((ErlangMacrosDefinition) macrosDefinition).getMacrosBody();
      List<ErlangExpression> expressionList = macrosBody != null ? macrosBody.getExpressionList() : ContainerUtil.emptyList();
      for (ErlangExpression ee : expressionList) {
        if (ee instanceof ErlangMaxExpression) {
          processRecordField(((ErlangMaxExpression) ee).getQAtom(), atoms, visited);
        }
        else if (ee instanceof ErlangAssignmentExpression) {
          ErlangExpression left = ((ErlangAssignmentExpression) ee).getLeft();
          if (left instanceof ErlangMaxExpression) {
            processRecordField(((ErlangMaxExpression) left).getQAtom(), atoms, visited);
          }
        }
        else if (ee instanceof ErlangFunctionCallExpression) {
          ErlangMacros m = ((ErlangFunctionCallExpression) ee).getQAtom().getMacros();
          if (m != null) {
            processRecordFields(m, atoms, visited);
          }
        }
        else if (ee instanceof ErlangGenericFunctionCallExpression) {
          ErlangQAtom qAtom = ContainerUtil.getFirstItem(((ErlangGenericFunctionCallExpression) ee).getQAtomList());
          ErlangMacros m = qAtom == null ? null : qAtom.getMacros();
          if (m != null) {
            processRecordFields(m, atoms, visited);
          }
        }
      }
      if (macrosBody != null) {
        for (ErlangTypedExpr typedExpr : PsiTreeUtil.getChildrenOfTypeAsList(macrosBody, ErlangTypedExpr.class)) {
          processRecordField(typedExpr.getQAtom(), atoms, visited);
        }
      }
    }
  }

  private static void processRecordField(@Nullable ErlangQAtom qAtom,
                                         @NotNull List<ErlangQAtom> atoms,
                                         @NotNull Set<ErlangMacrosDefinition> visited) {
    ErlangMacros m = qAtom == null ? null : qAtom.getMacros();
    if (m != null) {
      processRecordFields(m, atoms, visited);
    }
    else {
      ContainerUtil.addIfNotNull(atoms, qAtom);
    }
  }

  @Nullable
  public static PsiReference getReference(@NotNull ErlangRecordField o) {
    return getRecordFieldReference(o, o.getFieldNameAtom());
  }

  @NotNull
  public static PsiReference getReference(@NotNull ErlangFieldType o) {
    return getRecordFieldReference(o, o.getQAtom());
  }

  @Nullable
  private static PsiReference getRecordFieldReference(@NotNull PsiElement owner, @Nullable ErlangQAtom atom) {
    if (atom == null) return null;
    return new ErlangQAtomBasedReferenceImpl(owner, atom, getTextRangeForReference(owner, atom), getNameIdentifier(atom).getText()) {
      @Override
      public PsiElement resolveInner() {
        Pair<List<ErlangTypedExpr>, List<ErlangQAtom>> recordFields = getRecordFields(myQAtom);
        for (ErlangTypedExpr field : recordFields.first) {
          if (field.getName().equals(myReferenceName)) return field;
        }
        for (ErlangQAtom qAtom : recordFields.second) {
          ErlangAtom aa = qAtom.getAtom();
          if (aa != null) {
            if (myReferenceName.equals(aa.getName())) return qAtom;
          }
        }
        return null;
      }

      @Override
      public boolean isReferenceTo(@NotNull PsiElement element) {
        // a typed field in a macro body resolves to its q_atom (#149, #933)
        if (element instanceof ErlangTypedExpr && element.getParent() instanceof ErlangMacrosBody) {
          return getElement().getManager().areElementsEquivalent(resolve(), ((ErlangTypedExpr) element).getQAtom());
        }
        return super.isReferenceTo(element);
      }

      @NotNull
      @Override
      public Object @NotNull [] getVariants() {
        return ArrayUtil.EMPTY_OBJECT_ARRAY;
      }
    };
  }

  @Nullable
  public static PsiReference getReference(@NotNull ErlangIncludeString o) {
    return o.getTextLength() < 2 ? null :
           new PsiReferenceBase<>(o, TextRange.from(1, o.getTextLength() - 2)) {
             @Override
             public PsiElement resolve() {
               ErlangFile file = (ErlangFile) myElement.getContainingFile();
               PsiElement parent = myElement.getParent();
               List<ErlangFile> files = parent instanceof ErlangInclude ?
                                        getDirectlyIncludedFiles((ErlangInclude) parent, file) :
                                        getDirectlyIncludedFiles((ErlangIncludeLib) parent, file);
               return ContainerUtil.getFirstItem(files);
             }

             @Override
             public PsiElement bindToElement(@NotNull PsiElement element) throws IncorrectOperationException {
               if (!(element instanceof ErlangFile)) {
                 throw new IncorrectOperationException("Unexpected element");
               }

               String includeStringText = computeNewIncludeStringText((ErlangFile) element);
               if (includeStringText == null) {
                 throw new IncorrectOperationException("Failed to update include path");
               }

               myElement.getString().replace(
                 ErlangElementFactory.createIncludeString(element.getProject(), includeStringText).getString());
               return myElement;
             }

             @NotNull
             @Override
             public PsiElement handleElementRename(@NotNull String newName) throws IncorrectOperationException {
               PsiElement resolve = resolve();
               if (resolve instanceof ErlangFile) {
                 PsiElement st;
                 try {
                   String fileName = ((ErlangFile) resolve).getName();
                   String newIncludeString = StringUtil.unquoteString(myElement.getString().getText()).replace(fileName, newName);
                   st = ErlangElementFactory.createStringFromText(myElement.getProject(), newIncludeString);
                 }
                 catch (Exception e) {
                   st = null;
                 }

                 if (st != null) {
                   myElement.getString().replace(st);
                 }
               }
               return myElement;
             }

             @NotNull
             @Override
             public Object @NotNull [] getVariants() {
               return ArrayUtil.EMPTY_OBJECT_ARRAY;
             }

             @Nullable
             private String computeNewIncludeStringText(@NotNull ErlangFile newHeader) {
               VirtualFile newHeaderVirtualFile = newHeader.getVirtualFile();
               File newHeaderIoFile = VfsUtilCore.virtualToIoFile(newHeaderVirtualFile);

               ErlangFile file = (ErlangFile) myElement.getContainingFile();
               VirtualFile virtualFile = file.getVirtualFile();
               File ioDir = VfsUtilCore.virtualToIoFile(virtualFile.getParent());

               String relativePath = FileUtilRt.getRelativePath(ioDir, newHeaderIoFile);

               Module module = ModuleUtilCore.findModuleForPsiElement(file);
               for (VirtualFile includeDir : ErlangIncludeDirectoryUtil.getIncludeDirectories(module)) {
                 if (!VfsUtilCore.isAncestor(includeDir, newHeaderVirtualFile, true)) continue;

                 File includeIoDir = VfsUtilCore.virtualToIoFile(includeDir);
                 String includeDirToHeaderPath = FileUtilRt.getRelativePath(includeIoDir, newHeaderIoFile);
                 if (includeDirToHeaderPath != null &&
                     (relativePath == null || relativePath.length() > includeDirToHeaderPath.length())) {
                   relativePath = includeDirToHeaderPath;
                 }
               }

               return PathUtil.toSystemIndependentName(relativePath);
             }
           };
  }

  @NotNull
  public static PsiReference getReference(@NotNull ErlangFunctionCallExpression o) {
    PsiElement parent = o.getParent();
    ErlangModuleRef moduleReference = null;
    if (parent instanceof ErlangGlobalFunctionCallExpression) {
      moduleReference = ((ErlangGlobalFunctionCallExpression) parent).getModuleRef();
    }
    ErlangQAtom moduleAtom = moduleReference == null ? null : moduleReference.getQAtom();
    ErlangQAtom nameAtom = o.getQAtom();
    List<ErlangExpression> arguments = o.getArgumentList().getExpressionList();
    // foo() in -type t() :: ?LIST(foo()). is parsed as a call, but erlc expands it into a type: a use of the type foo/0
    if (nameAtom.getMacros() == null && inMacroArgumentOfType(o)) {
      boolean uncertain = ContainerUtil.exists(arguments, a -> PsiTreeUtil.findChildOfType(a, ErlangMacros.class, false) != null);
      return getModuleReference(o, nameAtom, arguments.size(), uncertain);
    }

    return new ErlangFunctionReferenceImpl(o, nameAtom, moduleAtom, arguments.size());
  }

  /** The element lies, through expressions only, in the argument list of a macro use that stands in a type. */
  private static boolean inMacroArgumentOfType(@NotNull PsiElement o) {
    for (PsiElement e = o.getParent(); e instanceof ErlangExpression || e instanceof ErlangArgumentList; e = e.getParent()) {
      if (e instanceof ErlangArgumentList && e.getParent() instanceof ErlangIntType) return true;
    }
    return false;
  }

  @Nullable
  public static PsiReference getReference(@NotNull ErlangFunctionWithArity o) {
    ErlangQVar prevVar = PsiTreeUtil.getPrevSiblingOfType(o, ErlangQVar.class);
    if (prevVar != null) return null;
    ErlangModuleRef moduleReference = PsiTreeUtil.getPrevSiblingOfType(o, ErlangModuleRef.class);
    boolean isModule = isModule(moduleReference);
    if (moduleReference != null && moduleReference.getQAtom().getMacros() != null && !isModule) return null;
    ErlangQAtom moduleAtom = moduleReference == null ? null : moduleReference.getQAtom();

    ErlangQAtom nameAtom = o.getQAtom();
    PsiElement arity = o.getInteger();
    return new ErlangFunctionReferenceImpl(o, nameAtom, isModule ? null : moduleAtom, getArity(arity));
  }

  static boolean isModule(@Nullable ErlangModuleRef moduleReference) {
    return moduleReference != null && isModuleMacro(moduleReference.getQAtom());
  }

  /** {@code ?MODULE} or its quoted spelling {@code ?'MODULE'}, which epp also expands to the module name. */
  private static boolean isModuleMacro(@NotNull ErlangQAtom atom) {
    ErlangMacros macros = atom.getMacros();
    ErlangMacrosName name = macros != null ? macros.getMacrosName() : null;
    return name != null && "MODULE".equals(StringUtil.unquoteString(name.getText(), '\''));
  }

  @NotNull
  public static PsiReference getReference(@NotNull ErlangExportFunction o) {
    PsiElement arity = o.getInteger();
    return new ErlangFunctionReferenceImpl(o, o.getQAtom(), null, getArity(arity));
  }

  @NotNull
  public static PsiReference getReference(@NotNull ErlangImportFunction o) {
    ErlangImportDirective importDirective = PsiTreeUtil.getParentOfType(o, ErlangImportDirective.class);
    ErlangModuleRef moduleRef = importDirective != null ? importDirective.getModuleRef() : null;
    ErlangQAtom moduleRefQAtom = moduleRef != null ? moduleRef.getQAtom() : null;
    int arity = getArity(o);
    return new ErlangFunctionReferenceImpl(o, o.getQAtom(), moduleRefQAtom, arity);
  }

  @NotNull
  public static PsiReference getReference(@NotNull ErlangCallbackFunction o) {
    PsiElement arity = o.getInteger();
    return new ErlangFunctionReferenceImpl(o, o.getQAtom(), null, getArity(arity));
  }

  public static int getArity(@Nullable PsiElement arity) {
    String text = arity == null ? "" : arity.getText();
    if (!DECIMAL_WITH_SEPARATORS.matcher(text).matches()) return -1;
    return StringUtil.parseInt(StringUtil.replace(text, "_", ""), -1);
  }

  @Nullable
  public static PsiReference getReference(@NotNull ErlangMacros o) {
    return getReference(o, o.getMacrosName());
  }

  @Nullable
  public static PsiReference getReference(@Nullable ErlangMacrosName o) {
    // Inside ?NAME the use element carries the reference over the same name: one usage per use
    // (with the macro layer off, master's second reference stays)
    if (o != null && o.getParent() instanceof ErlangMacros && ErlangMacroLayer.isEnabled()) return null;
    return o!= null ? getReference(o, o) : null;
  }

  @Nullable
  static PsiReference getReference(@NotNull PsiElement owner, @Nullable ErlangMacrosName o) {
    return o != null ? new ErlangMacrosReferenceImpl(owner, o) : null;
  }

  @NotNull
  public static PsiReference getReference(@NotNull ErlangTypeRef o) {
    List<ErlangType> arguments = getTypeRefArguments(o);
    if (arguments == null) return getModuleReference(o, o.getQAtom(), -1, false);
    // a macro can expand to several arguments, so the counted arity may be wrong
    boolean uncertain = ContainerUtil.exists(arguments, a -> PsiTreeUtil.findChildOfType(a, ErlangMacros.class, false) != null);
    return getModuleReference(o, o.getQAtom(), arguments.size(), uncertain);
  }

  @Nullable
  private static List<ErlangType> getTypeRefArguments(@NotNull ErlangTypeRef o) {
    PsiElement parent = o.getParent();
    if (!(parent instanceof ErlangType type) || type.getParLeft() == null) return null;
    return PsiTreeUtil.getChildrenOfTypeAsList(type, ErlangType.class);
  }

  @NotNull
  private static PsiReference getModuleReference(@NotNull ErlangCompositeElement o, @NotNull ErlangQAtom atom, int arity, boolean arityUncertain) {
    ErlangModuleRef moduleRef = PsiTreeUtil.getPrevSiblingOfType(o, ErlangModuleRef.class);
    return new ErlangTypeReferenceImpl(o, atom, moduleRef, arity, arityUncertain);
  }

  @NotNull
  public static PsiReference getReference(@NotNull ErlangExportType o) {
    return getModuleReference(o, o.getQAtom(), getArity(o.getInteger()), false);
  }

  public static boolean inDefinitionBeforeArgumentList(PsiElement psiElement) {
    return inArgumentDefinition(psiElement) && inArgumentList(psiElement) && PsiTreeUtil.getParentOfType(psiElement, ErlangArgumentDefinition.class, ErlangArgumentList.class) instanceof ErlangArgumentDefinition;
  }

  public static boolean inArgumentDefinition(PsiElement psiElement) {
    return PsiTreeUtil.getParentOfType(psiElement, ErlangArgumentDefinition.class) != null;
  }

  public static boolean inArgumentList(PsiElement psiElement) {
    ErlangArgumentList argList = PsiTreeUtil.getParentOfType(psiElement, ErlangArgumentList.class, true,
      ErlangFunctionCallExpression.class, ErlangFunClause.class, ErlangListComprehension.class);
    PsiElement parent = argList != null ? argList.getParent() : null;
    return parent instanceof ErlangFunctionCallExpression && ((ErlangFunctionCallExpression) parent).getQAtom().getMacros() == null;
  }

  public static boolean inFunctionTypeArgument(PsiElement psiElement) {
    ErlangType topType = PsiTreeUtil.getParentOfType(psiElement, ErlangType.class);
    return PsiTreeUtil.getParentOfType(topType, ErlangFunTypeArguments.class) != null;
  }

  public static boolean inDefine(PsiElement psiElement) {
    return PsiTreeUtil.getParentOfType(psiElement, ErlangMacrosDefinition.class) != null;
  }

  public static boolean inMacroCallArguments(@NotNull PsiElement psiElement) {
    PsiElement child = psiElement;
    ErlangFunctionCallExpression functionCall;
    while ((functionCall = PsiTreeUtil.getParentOfType(child, ErlangFunctionCallExpression.class, true)) != null) {
      boolean isMacroCall = functionCall.getQAtom().getMacros() != null;
      if (isMacroCall && PsiTreeUtil.isAncestor(functionCall.getArgumentList(), psiElement, true)) {
        return true;
      }
      child = functionCall;
    }
    return false;
  }

  /**
   * Whether the element is in the arguments of a macro call, in an expression or a type, where the macro is not known
   * to take no parameters. The compiler sees such an argument only as the macro body uses it.
   */
  public static boolean inParameterizedMacroCallArguments(@NotNull PsiElement psiElement) {
    for (ErlangArgumentList arguments = PsiTreeUtil.getParentOfType(psiElement, ErlangArgumentList.class);
         arguments != null;
         arguments = PsiTreeUtil.getParentOfType(arguments, ErlangArgumentList.class)) {
      PsiElement callee = PsiTreeUtil.skipWhitespacesAndCommentsBackward(arguments);
      ErlangMacros macros = callee instanceof ErlangQAtom ? ((ErlangQAtom) callee).getMacros() : ObjectUtils.tryCast(callee, ErlangMacros.class);
      if (macros != null && !isMacroWithoutParameters(macros)) return true;
    }
    return false;
  }

  private static boolean isMacroWithoutParameters(@NotNull ErlangMacros macros) {
    ErlangMacrosName macrosName = macros.getMacrosName();
    PsiFile file = macros.getContainingFile();
    if (macrosName == null) return false;
    String name = getNameIdentifier(macrosName).getText();
    if (PREDEFINED_MACROS_WITHOUT_PARAMETERS.contains(name)) return true;
    if (!(file instanceof ErlangFile erlangFile) || DumbService.isDumb(file.getProject())) return false;
    List<ErlangMacrosDefinition> definitions = ContainerUtil.filter(
      ContainerUtil.concat(erlangFile.getMacroses(), getErlangMacrosFromIncludes(erlangFile, true, "")),
      definition -> name.equals(definition.getName()));
    return !definitions.isEmpty() && ContainerUtil.and(definitions, definition -> definition.getArgumentDefinitionList() == null);
  }

  public static boolean inCallback(PsiElement psiElement) {
    return PsiTreeUtil.getParentOfType(psiElement, ErlangCallbackSpec.class) != null;
  }

  public static boolean inRecordDefinition(PsiElement psiElement) {
    return PsiTreeUtil.getParentOfType(psiElement, ErlangRecordDefinition.class) != null;
  }

  public static boolean inAtomAttribute(PsiElement psiElement) {
    return PsiTreeUtil.getParentOfType(psiElement, ErlangAtomAttribute.class, ErlangIfAtomAttribute.class, ErlangTypeDefinition.class) != null;
  }

  public static boolean inSpecification(PsiElement psiElement) {
    return PsiTreeUtil.getParentOfType(psiElement, ErlangSpecification.class) != null;
  }

  public static boolean inColonQualified(PsiElement psiElement) {
    return PsiTreeUtil.getParentOfType(psiElement, ErlangColonQualifiedExpression.class) != null;
  }

  /**
   * Check whether expression is used in a binary expression after the colon, like <<_:Var>>
   */
  public static boolean isBinaryWidthExpression(PsiElement psiElement) {
    // the size of a segment is everything after its ':', as in <<X:N>> or <<X:(N*8)>>,
    // except variables under a construct inside the size that can bind them, like a comprehension or a fun
    ErlangBinElement element = PsiTreeUtil.getParentOfType(psiElement, ErlangBinElement.class, true,
      ErlangListComprehension.class, ErlangFunExpression.class, ErlangCrClause.class, ErlangTryClause.class,
      ErlangClauseBody.class, ErlangBeginEndExpression.class, ErlangTryExpression.class, ErlangMaybeExpression.class,
      ErlangAssignmentExpression.class, ErlangMaybeMatchExpression.class);
    PsiElement colon = element != null ? element.getColon() : null;
    return colon != null && psiElement.getTextOffset() > colon.getTextOffset();
  }

  /**
   * Check whether expression is used in the key of a ':=' map entry, like #{Key := Val}
   */
  public static boolean inMapPatternKey(PsiElement psiElement) {
    // the key of a ':=' map entry is a use of a variable, never a binding,
    // except variables under a construct inside the key that can bind them, like a comprehension or a fun
    ErlangMapEntry entry = findEnclosingMapEntry(psiElement);
    while (entry != null) {
      List<ErlangExpression> expressions = entry.getExpressionList();
      if (entry.getMatch() != null && !expressions.isEmpty() && PsiTreeUtil.isAncestor(expressions.get(0), psiElement, false)) {
        return true;
      }
      entry = findEnclosingMapEntry(entry);
    }
    return false;
  }

  @Nullable
  private static ErlangMapEntry findEnclosingMapEntry(@NotNull PsiElement psiElement) {
    return PsiTreeUtil.getParentOfType(psiElement, ErlangMapEntry.class, true,
      ErlangArgumentDefinitionList.class, ErlangListComprehension.class, ErlangFunExpression.class,
      ErlangCrClause.class, ErlangTryClause.class, ErlangClauseBody.class, ErlangBeginEndExpression.class,
      ErlangTryExpression.class, ErlangMaybeExpression.class, ErlangAssignmentExpression.class,
      ErlangMaybeMatchExpression.class);
  }

  public static boolean inLeftPartOfAssignment(@NotNull PsiElement psiElement) {
    return inLeftPartOfAssignment(psiElement, true);
  }

  public static boolean inLeftPartOfAssignment(@NotNull PsiElement psiElement, boolean strict) {
    // '=' assignment
    ErlangAssignmentExpression assignment = PsiTreeUtil.getParentOfType(psiElement, ErlangAssignmentExpression.class, true);
    while (assignment != null) {
      if (PsiTreeUtil.isAncestor(assignment.getLeft(), psiElement, strict)) {
        return true;
      }
      assignment = PsiTreeUtil.getParentOfType(assignment, ErlangAssignmentExpression.class, true);
    }
    // '?=' maybe assignment
    ErlangMaybeMatchExpression maybeMatchAssignment = PsiTreeUtil.getParentOfType(psiElement, ErlangMaybeMatchExpression.class, true);
    while (maybeMatchAssignment != null) {
      if (PsiTreeUtil.isAncestor(maybeMatchAssignment.getLeft(), psiElement, strict)) {
        return true;
      }
      maybeMatchAssignment = PsiTreeUtil.getParentOfType(maybeMatchAssignment, ErlangMaybeMatchExpression.class, true);
    }
    return false;
  }

  public static boolean isForceSkipped(@NotNull ErlangQVar o) {
    return o.getName().startsWith("_");
  }

  @NotNull
  public static List<LookupElement> getFunctionLookupElements(@NotNull PsiFile containingFile, boolean withArity, @Nullable ErlangQAtom moduleAtom) {
    if (containingFile instanceof ErlangFile && !ErlangParserUtil.isApplicationConfigFileType(containingFile)) {
      List<ErlangFunction> functions = new SmartList<>();
      List<LookupElement> lookupElements = new SmartList<>();

      ErlangSdkRelease release = ErlangSdkType.getRelease(containingFile);
      if (moduleAtom != null) {
        String moduleName = getQualifierModuleName(moduleAtom);
        functions.addAll(getExternalFunctionForCompletion(containingFile.getProject(), moduleName));

        if (release == null || release.needBifCompletion(moduleName)) {
          addBifs(lookupElements, ErlangBifTable.getBifs(moduleName), withArity);
        }
        addBifs(lookupElements, ErlangBifTable.getBifs("", ErlangBifTable.MODULE_INFO), withArity);
      }
      else {
        ErlangFile erlangFile = (ErlangFile) containingFile;
        ErlangSdkRelease sdkRelease = ErlangSdkType.getSdkRelease(containingFile);
        functions.addAll(erlangFile.getFunctions());
        functions.addAll(ContainerUtil.filter(getExternalFunctionForCompletion(containingFile.getProject(), "erlang"),
                                              f -> ErlangBifTable.isAutoImported(f.getName(), f.getArity(), sdkRelease)));

        List<ErlangImportFunction> directlyImported = erlangFile.getImportedFunctions();
        List<ErlangImportFunction> importsFromIncludes = getImportsFromIncludes(erlangFile, true, "", 0);
        for (ErlangImportFunction importFunction : ContainerUtil.concat(directlyImported, importsFromIncludes)) {
          LookupElement element = createFunctionLookupElement(getName(importFunction), getArity(importFunction), withArity, ErlangCompletionContributor.MODULE_FUNCTIONS_PRIORITY);
          lookupElements.add(element);
        }

        if (!withArity && (release == null || release.needBifCompletion("erlang"))) {
          addBifs(lookupElements, ContainerUtil.filter(ErlangBifTable.getBifs("erlang"),
                                                      b -> ErlangBifTable.isAutoImported(b.getName(), b.getArity(), sdkRelease)));
        }
        if (!withArity && (release == null || release.needBifCompletion(""))) {
          addBifs(lookupElements, ErlangBifTable.getBifs(""));
        }
      }

      functions.addAll(getErlangFunctionsFromIncludes((ErlangFile) containingFile, true, "", 0));
      lookupElements.addAll(createFunctionLookupElements(functions, withArity));
      return lookupElements;
    }
    return Collections.emptyList();
  }

  private static void addBifs(@NotNull List<LookupElement> lookupElements, @NotNull Collection<ErlangBifDescriptor> bifs) {
    for (ErlangBifDescriptor bif : bifs) {
      lookupElements.add(createFunctionLookupElement(bif.getName(), bif.getArity(), false, ErlangCompletionContributor.BIF_PRIORITY));
    }
  }

  @NotNull
  public static Collection<LookupElement> getAllExportedFunctionsWithModuleLookupElements(@NotNull Project project,
                                                                                          boolean withArity,
                                                                                          @Nullable String exclude) {
    List<LookupElement> lookupElements = new SmartList<>();
    for (String moduleName : ErlangModuleIndex.getNames(project)) {
      if (moduleName.equals(exclude)) continue;
      for (ErlangFunction function : getExternalFunctionForCompletion(project, moduleName)) {
        String functionName = function.getName();
        String fullName = moduleName + ":" + functionName;
        int arity = function.getArity();
        lookupElements.add(
          PrioritizedLookupElement.withPriority(
            LookupElementBuilder.create(function, fullName)
              .withIcon(ErlangIcons.FUNCTION).withTailText("/" + arity)
              .withInsertHandler(getInsertHandler(functionName, moduleName, arity, withArity)),
            ErlangCompletionContributor.EXTERNAL_FUNCTIONS_PRIORITY));
      }
    }
    return lookupElements;
  }

  private static void addBifs(@NotNull List<LookupElement> lookupElements, @NotNull Collection<ErlangBifDescriptor> bifs, boolean withArity) {
    for (ErlangBifDescriptor bif : bifs) {
      lookupElements.add(createFunctionLookupElement(bif.getName(), bif.getArity(), withArity, ErlangCompletionContributor.MODULE_FUNCTIONS_PRIORITY));
    }
  }

  @NotNull
  public static List<LookupElement> createFunctionLookupElements(@NotNull List<ErlangFunction> functions, final boolean withArity) {
    return ContainerUtil.map(functions, function -> createFunctionsLookupElement(function, withArity, ErlangCompletionContributor.MODULE_FUNCTIONS_PRIORITY));
  }

  @NotNull
  private static LookupElement createFunctionsLookupElement(@NotNull ErlangFunction function, boolean withArity, double priority) {
    int arity = function.getArity();
    return PrioritizedLookupElement.withPriority(LookupElementBuilder.create(function)
      .withIcon(ErlangIcons.FUNCTION).withTailText("/" + arity)
      .withInsertHandler(getInsertHandler(function.getName(), arity, withArity)), priority);
  }

  @NotNull
  public static LookupElement createFunctionLookupElement(@NotNull String name, int arity, boolean withArity, int priority) {
    return PrioritizedLookupElement.withPriority(LookupElementBuilder.create(name + arity, name)
      .withIcon(ErlangIcons.FUNCTION).withTailText("/" + arity)
      .withInsertHandler(getInsertHandler(name, arity, withArity)), priority);
  }

  @NotNull
  private static InsertHandler<LookupElement> getInsertHandler(@NotNull final String name, final int arity, boolean withArity) {
    return getInsertHandler(name, null, arity, withArity);
  }

  @NotNull
  private static InsertHandler<LookupElement> getInsertHandler(@NotNull final String name, @Nullable final String moduleName, final int arity, boolean withArity) {
    return !withArity ? new ParenthesesInsertHandler<>() {
      @Override
      public void handleInsert(@NotNull InsertionContext context, @NotNull LookupElement item) {
        QuoteInsertHandler.process(name, moduleName, context);
        super.handleInsert(context, item);
      }

      @Override
      protected boolean placeCaretInsideParentheses(InsertionContext context, LookupElement item) {
        return arity > 0;
      }
    } : new BasicInsertHandler<>() {
      @Override
      public void handleInsert(@NotNull InsertionContext context, @NotNull LookupElement item) {
        QuoteInsertHandler.process(name, moduleName, context);
        Editor editor = context.getEditor();
        Document document = editor.getDocument();
        context.commitDocument();
        ErlangCallbackFunction callback = PsiTreeUtil.getParentOfType(context.getFile().findElementAt(context.getStartOffset()), ErlangCallbackFunction.class);
        if (callback != null && callback.getCurlyLeft() != null) {
          insertTupleArity(callback, context);
          return;
        }
        PsiElement next = findNextToken(context);
        ASTNode intNode = FormatterUtil.getNextNonWhitespaceSibling(next != null ? next.getNode() : null);

        if (next != null && "/".equals(next.getText())) {
          next.delete();
        }
        if (intNode != null && intNode.getElementType() == ErlangTypes.ERL_INTEGER) {
          intNode.getPsi().delete();
        }
        PsiDocumentManager.getInstance(context.getProject()).doPostponedOperationsAndUnblockDocument(document);
        document.insertString(context.getTailOffset(), "/" + arity);
        editor.getCaretModel().moveToOffset(context.getTailOffset());
      }

      private void insertTupleArity(@NotNull ErlangCallbackFunction callback, @NotNull InsertionContext context) {
        Document document = context.getDocument();
        PsiElement comma = callback.getComma();
        PsiElement integer = callback.getInteger();
        int start = comma != null ? comma.getTextRange().getStartOffset() : context.getTailOffset();
        int end = integer != null ? integer.getTextRange().getEndOffset() : comma != null ? comma.getTextRange().getEndOffset() : start;
        document.replaceString(start, end, ", " + arity);
        context.getEditor().getCaretModel().moveToOffset(start + 2 + String.valueOf(arity).length());
      }

      @Nullable
      private static PsiElement findNextToken(@NotNull InsertionContext context) {
        PsiFile file = context.getFile();
        PsiElement element = file.findElementAt(context.getTailOffset());
        if (element instanceof PsiWhiteSpace) {
          element = file.findElementAt(element.getTextRange().getEndOffset());
        }
        return element;
      }
    };
  }

  @NotNull
  public static List<LookupElement> getMacrosLookupElements(@NotNull PsiFile containingFile) {
    if (containingFile instanceof ErlangFile) {
      List<ErlangMacrosDefinition> concat = ContainerUtil.concat(((ErlangFile) containingFile).getMacroses(), getErlangMacrosFromIncludes((ErlangFile) containingFile, true, ""));
      List<LookupElement> fromFile = ContainerUtil.map(
        concat,
        md -> LookupElementBuilder.create(md).withIcon(ErlangIcons.MACROS));
      List<LookupElement> stdMacros = new SmartList<>();
      for (String m : COMPLETION_MACROS) {
        stdMacros.add(LookupElementBuilder.create(m).withIcon(ErlangIcons.MACROS));
      }
      return ContainerUtil.concat(fromFile, stdMacros);
    }
    return Collections.emptyList();
  }

  @NotNull
  public static List<LookupElement> getRecordLookupElements(@NotNull PsiFile containingFile) {
    if (containingFile instanceof ErlangFile) {
      return createRecordLookupElements(getVisibleRecords((ErlangFile) containingFile));
    }
    return Collections.emptyList();
  }

  @NotNull
  public static List<LookupElement> getRecordLookupElements(@NotNull ErlangRecordRef recordRef) {
    ErlangImportRecordAttribute importRecordAttribute = PsiTreeUtil.getParentOfType(recordRef, ErlangImportRecordAttribute.class);
    if (importRecordAttribute != null) {
      return createRecordLookupElements(getRecordsFromModule(importRecordAttribute.getModuleRef(), true));
    }

    ErlangExportRecordAttribute exportRecordAttribute = PsiTreeUtil.getParentOfType(recordRef, ErlangExportRecordAttribute.class);
    if (exportRecordAttribute != null) {
      PsiFile containingFile = recordRef.getContainingFile();
      if (containingFile instanceof ErlangFile erlangFile) {
        return createRecordLookupElements(ContainerUtil.concat(erlangFile.getRecords(), getErlangRecordFromIncludes(erlangFile, true, "")));
      }
      return Collections.emptyList();
    }

    ErlangModuleRef moduleRef = recordRef.getModuleRef();
    if (moduleRef != null) {
      return createRecordLookupElements(getRecordsFromModule(moduleRef, true));
    }

    return getRecordLookupElements(recordRef.getContainingFile());
  }

  @NotNull
  private static List<ErlangRecordDefinition> getVisibleRecords(@NotNull ErlangFile containingFile) {
    return ContainerUtil.concat(
      containingFile.getRecords(),
      getErlangRecordFromIncludes(containingFile, true, ""),
      getImportedRecords(containingFile, true, "")
    );
  }

  @NotNull
  private static List<LookupElement> createRecordLookupElements(@NotNull List<ErlangRecordDefinition> records) {
    return ContainerUtil.map(
      records,
      rd -> LookupElementBuilder.create(rd).withIcon(ErlangIcons.RECORD));
  }

  @NotNull
  public static List<LookupElement> getTypeLookupElements(@NotNull PsiFile containingFile, boolean addBuiltInTypes, final boolean withArity, boolean exportedOnly) {
    if (containingFile instanceof ErlangFile erlangFile) {
      List<ErlangTypeDefinition> types = ContainerUtil.concat(erlangFile.getTypes(), getErlangTypeFromIncludes(erlangFile, true, "", -1));
      if (exportedOnly) {
        Set<String> exportedTypes = getExportedTypeSignatures(erlangFile);
        types = ContainerUtil.filter(types, t -> exportedTypes.contains(getExportTypeSignature(t)));
      }

      Set<String> typeNames = ContainerUtil.map2Set(types, t -> t.getName() + "/" + getArity(t));
      List<LookupElement> builtInTypes = new ArrayList<>();
      for (String s : addBuiltInTypes ? BUILT_IN_TYPES : Set.<String>of()) {
        List<Integer> arities = ContainerUtil.filter(BUILT_IN_TYPE_ARITIES.getOrDefault(s, List.of(0)), a -> !typeNames.contains(s + "/" + a));
        if (arities.isEmpty()) continue;
        builtInTypes.add(PrioritizedLookupElement.withPriority(
          LookupElementBuilder.create(s).withIcon(ErlangIcons.TYPE).withTailText("/" + StringUtil.join(arities, ","))
            .withInsertHandler(ParenthesesInsertHandler.getInstance(!arities.contains(0))),
          ErlangCompletionContributor.TYPE_PRIORITY));
      }

      List<LookupElement> foundedTypes = ContainerUtil.map(
        types,
        rd -> PrioritizedLookupElement.withPriority(
          LookupElementBuilder.create(rd).withIcon(ErlangIcons.TYPE).withTailText("/" + getArity(rd)).withInsertHandler(getInsertHandler(rd.getName(), getArity(rd), withArity)),
          ErlangCompletionContributor.TYPE_PRIORITY));
      return ContainerUtil.concat(foundedTypes, builtInTypes);
    }
    return Collections.emptyList();
  }

  @NotNull
  public static Set<String> getExportedTypeSignatures(@NotNull ErlangFile file) {
    Set<String> result = new HashSet<>();
    List<ErlangFile> files = new ArrayList<>(getIncludedFiles(file));
    files.add(file);
    for (ErlangFile f : files) {
      for (ErlangAttribute attribute : f.getAttributes()) {
        ErlangExportTypeAttribute exportTypeAttribute = attribute.getExportTypeAttribute();
        ErlangExportTypes exportTypes = exportTypeAttribute != null ? exportTypeAttribute.getExportTypes() : null;
        if (exportTypes == null) continue;
        for (ErlangExportType exportType : exportTypes.getExportTypeList()) {
          result.add(ErlangRunningState.atomName(getName(exportType.getQAtom())) + "/" + getArity(exportType.getInteger()));
        }
      }
    }
    return result;
  }

  /** The name/arity of a type as {@link #getExportedTypeSignatures} has it: the atom name with its escapes decoded. */
  @NotNull
  public static String getExportTypeSignature(@NotNull ErlangTypeDefinition o) {
    return ErlangRunningState.atomName(o.getName()) + "/" + getArity(o);
  }

  public static int getArity(@NotNull ErlangTypeDefinition o) {
    ErlangTypeDefinitionStub stub = o.getStub();
    if (stub != null) return stub.getArity();
    ErlangArgumentDefinitionList argumentDefinitionList = o.getArgumentDefinitionList();
    if (argumentDefinitionList == null) return 0;
    return argumentDefinitionList.getArgumentDefinitionList().size();
  }

  private static int calculateFunctionClauseArity(@NotNull ErlangFunctionClause clause) {
    ErlangArgumentDefinitionList argumentDefinitionList = clause.getArgumentDefinitionList();
    return argumentDefinitionList.getArgumentDefinitionList().size();
  }

  @NotNull
  public static String getName(@NotNull ErlangFunction o) {
    return getNameImpl(o);
  }

  @NotNull
  public static String getName(@NotNull ErlangImportFunction o) {
    return getName(o.getQAtom());
  }

  @NotNull
  public static String getName(@NotNull ErlangQVar o) {
    return o.getText();
  }

  public static int getArity(@NotNull ErlangFunction o) {
    ErlangFunctionStub stub = o.getStub();
    if (stub != null) return stub.getArity();
    return o.getFirstClause().getArgumentDefinitionList().getArgumentDefinitionList().size();
  }

  public static int getArity(@NotNull ErlangSpecification o) {
    ErlangSpecificationStub stub = o.getStub();
    if (stub != null) return stub.getArity();

    ErlangFunTypeSigs signature = getSignature(o);
    List<ErlangTypeSig> typeSigs = signature != null ? signature.getTypeSigList()
                                                     : ContainerUtil.emptyList();
    ErlangTypeSig sig = !typeSigs.isEmpty() ? typeSigs.getFirst() : null;
    return sig != null ? sig.getFunType().getFunTypeArguments().getTypeList().size() : -1;
  }

  public static int getArity(@NotNull ErlangImportFunction o) {
    return getArity(o.getInteger());
  }

  @NotNull
  public static String getName(@NotNull ErlangRecordDefinition o) {
    return getNameImpl(o);
  }

  @NotNull
  public static PsiElement getNameIdentifier(@NotNull ErlangRecordDefinition o) {
    ErlangQAtom atom = o.getQAtom();
    return atom != null ? getNameIdentifier(atom) : o;
  }

  public static int getTextOffset(@NotNull ErlangRecordDefinition o) {
    if (o.getNameIdentifier() == o) return 0;//o.getNode().getTextOffset();
    return o.getNameIdentifier().getTextOffset();
  }

  @NotNull
  public static PsiElement getNameIdentifier(@NotNull ErlangQVar o) {
    return o;
  }

  @NotNull
  public static PsiElement getNameIdentifier(@NotNull ErlangQAtom o) {
    ErlangAtom atom = o.getAtom();
    return atom != null ? getNameIdentifier(atom) : o;
  }

  @NotNull
  public static String getName(@NotNull ErlangQAtom o) {
    return getNameIdentifier(o).getText();
  }

  /** The module that the qualifier of {@code module:} names: {@code ?MODULE} is the module of its own file. */
  @NotNull
  public static String getQualifierModuleName(@NotNull ErlangQAtom moduleAtom) {
    if (isModuleMacro(moduleAtom)) {
      ErlangModule module = moduleAtom.getContainingFile() instanceof ErlangFile file ? file.getModule() : null;
      if (module != null) return module.getName();
    }
    return getName(moduleAtom);
  }

  @NotNull
  public static PsiElement getNameIdentifier(@NotNull ErlangMacrosName o) {
    ErlangAtom atom = o.getAtom();
    if (atom != null) {
      return getNameIdentifier(atom);
    }
    return ObjectUtils.notNull(o.getVar(), o);
  }

  @NotNull
  public static PsiElement getNameIdentifier(@NotNull ErlangFunction o) {
    return getNameIdentifier(o.getAtomName());
  }

  @Nullable
  public static PsiReference getReferenceInternal(@NotNull ErlangRecordExpression o) {
    ErlangRecordRef recordRef = o.getRecordRef();
    return recordRef != null ? recordRef.getReference() : null;
  }

  @NotNull
  public static PsiReference getReference(@NotNull ErlangRecordRef o) {
    return createRecordRef(o, o.getQAtom());
  }

  @NotNull
  public static ErlangRecordReferenceImpl createRecordRef(@NotNull ErlangQAtom atom) {
    return createRecordRef(atom, atom);
  }

  @NotNull
  private static ErlangRecordReferenceImpl createRecordRef(@NotNull PsiElement owner, @NotNull ErlangQAtom atom) {
    return new ErlangRecordReferenceImpl(owner, atom);
  }

  @NotNull
  public static PsiReference getReference(@NotNull ErlangModuleRef o) {
    return createModuleReference(o, o.getQAtom());
  }

  @NotNull
  public static PsiReference createModuleReference(@NotNull ErlangQAtom atom) {
    return createModuleReference(atom, atom);
  }

  @NotNull
  private static PsiReference createModuleReference(@NotNull PsiElement owner, @NotNull ErlangQAtom atom) {
    return new ErlangModuleReferenceImpl(owner, atom);
  }

  @Nullable
  @Contract("null->null")
  public static ErlangFile resolveToFile(@Nullable ErlangModuleRef ref) {
    PsiReference reference = ref != null ? ref.getReference() : null;
    PsiElement resolved = reference != null ? reference.resolve() : null;
    return ObjectUtils.tryCast(resolved != null ? resolved.getContainingFile() : null, ErlangFile.class);
  }

  @Nullable
  private static ErlangFunction resolveToFunction(@Nullable ErlangFunctionCallExpression call) {
    PsiReference reference = call != null ? call.getReference() : null;
    PsiElement resolvedFunction = reference != null ? reference.resolve() : null;
    return ObjectUtils.tryCast(resolvedFunction, ErlangFunction.class);
  }

  @Nullable
  private static ErlangExpression getFunctionCallArgument(@NotNull ErlangFunctionCallExpression call,
                                                          @Nullable PsiElement child) {
    ErlangArgumentList argumentList = call.getArgumentList();
    PsiElement argument = child;
    PsiElement parent;
    while (argument != null && (parent = argument.getParent()) != argumentList) {
      argument = parent;
    }
    return ObjectUtils.tryCast(argument, ErlangExpression.class);
  }

  private static int getPositionInFunctionCall(@NotNull ErlangFunctionCallExpression call, @Nullable PsiElement child) {
    return call.getArgumentList().getExpressionList().indexOf(getFunctionCallArgument(call, child));
  }

  public static boolean renameQAtom(@Nullable ErlangQAtom qAtom, String newName) {
    return renameAtom(qAtom != null ? qAtom.getAtom() : null, newName);
  }

  public static boolean renameAtom(@Nullable ErlangAtom atom, String newName) {
    if (atom != null) {
      atom.setName(newName);
      return true;
    }
    return false;
  }

  @NotNull
  public static PsiElement setName(@NotNull ErlangFunction o, @NotNull String newName) {
    List<ErlangAtom> atoms = new ArrayList<>();
    for (ErlangFunctionClause clause : o.getFunctionClauseList()) {
      ErlangQAtom qAtom = clause.getQAtom();
      ErlangAtom atom = qAtom != null ? qAtom.getAtom() : null;
      if (atom != null) atoms.add(atom);
    }
    if (!renameAtomsInDocument(o.getContainingFile(), atoms, newName)) {
      for (ErlangAtom atom : atoms) renameAtom(atom, newName);
    }
    return o;
  }

  // one document change and one commit for all the clause names: a PSI replace per clause checks the whole file
  // and adds a reformat range each time, which makes a function with many clauses take quadratic time (#1580)
  private static boolean renameAtomsInDocument(@Nullable PsiFile file, @NotNull List<ErlangAtom> atoms, @NotNull String newName) {
    String text = toAtomName(newName);
    if (file == null || atoms.size() < 2 || text == null) return false;
    PsiDocumentManager manager = PsiDocumentManager.getInstance(file.getProject());
    Document document = manager.getDocument(file);
    if (document == null) return false;
    manager.doPostponedOperationsAndUnblockDocument(document);
    List<TextRange> ranges = new ArrayList<>(atoms.size());
    for (ErlangAtom atom : atoms) ranges.add(atom.getTextRange());
    ranges.sort(Comparator.comparingInt(TextRange::getStartOffset).reversed());
    for (TextRange range : ranges) document.replaceString(range.getStartOffset(), range.getEndOffset(), text);
    manager.commitDocument(document);
    return true;
  }

  @NotNull
  public static PsiElement setName(@NotNull ErlangQVar o, @NotNull String newName) {
    o.replace(ErlangElementFactory.createQVarFromText(o.getProject(), newName));
    return o;
  }

  @NotNull
  public static PsiElement setName(@NotNull ErlangRecordDefinition o, @NotNull String newName) {
    renameQAtom(o.getQAtom(), newName);
    return o;
  }

  @NotNull
  public static PsiElement setName(@NotNull ErlangTypeDefinition o, @NotNull String newName) {
    renameQAtom(o.getQAtom(), newName);
    return o;
  }

  @NotNull
  public static PsiElement setName(@NotNull ErlangSpecification o, @NotNull String newName) {
    ErlangFunTypeSigs sigs = o.getFunTypeSigs();
    renameQAtom(sigs != null ? sigs.getSpecFun().getQAtom() : null, newName);
    return o;
  }

  @NotNull
  public static String getName(@NotNull ErlangModule o) {
    return getNameImpl(o);
  }

  @NotNull
  public static String getName(@NotNull ErlangSpecification o) {
    ErlangSpecificationStub stub = o.getStub();
    String nameFromStub = stub != null ? stub.getName() : null;
    if (nameFromStub != null) return nameFromStub;

    ErlangFunTypeSigs signature = getSignature(o);
    ErlangAtom atom = signature != null ? signature.getSpecFun().getQAtom().getAtom() : null;
    return atom != null ? atom.getName() : "";
  }

  @NotNull
  public static PsiElement setName(@NotNull ErlangModule o, @NotNull String newName) {
    VirtualFile virtualFile = o.getContainingFile().getVirtualFile();
    if (virtualFile != null) {
      try {
        String ext = FileUtilRt.getExtension(virtualFile.getName());
        virtualFile.rename(o, StringUtil.replace(newName, "'", "") + "." + ext);
        renameQAtom(o.getQAtom(), newName);
      } catch (Exception ignored) {
      }
    }
    return o;
  }

  @NotNull
  public static PsiElement getNameIdentifier(@NotNull ErlangModule o) {
    ErlangQAtom qAtom = o.getQAtom();
    return qAtom != null ? getNameIdentifier(qAtom) : o;
  }

  public static int getTextOffset(@NotNull ErlangModule o) {
    if (o.getNameIdentifier() == o) return 0; //o.getNode().getTextOffset();
    return o.getNameIdentifier().getTextOffset();
  }

  @NotNull
  public static String getName(@NotNull ErlangFunctionCallExpression o) {
    return o.getNameIdentifier().getText();
  }

  @NotNull
  public static PsiElement getNameIdentifier(@NotNull ErlangFunctionCallExpression o) {
    return getNameIdentifier(o.getQAtom());
  }

  public static int getTextOffset(@NotNull ErlangFunctionCallExpression o) {
    return o.getQAtom().getTextOffset();
  }

  @SuppressWarnings("UnusedParameters")
  public static boolean processDeclarations(@NotNull ErlangListComprehension o, @NotNull PsiScopeProcessor processor, @NotNull ResolveState state, PsiElement lastParent, @NotNull PsiElement place) {
    if (lastParent == null) return processDeclarationRecursive(o, processor, state);
    // the qualifiers nearest to the place first: a qualifier sees the earlier ones, the template sees all of them, the last one first
    // a filter is a bare expression, not an ErlangLcExpression, so the qualifiers are all the elements after '||'
    List<ErlangCompositeElement> qualifiers = new SmartList<>();
    boolean afterBars = false;
    for (PsiElement child = o.getFirstChild(); child != null; child = child.getNextSibling()) {
      if (child.getNode().getElementType() == ErlangTypes.ERL_OR_OR) afterBars = true;
      else if (afterBars && child instanceof ErlangCompositeElement qualifier) qualifiers.add(qualifier);
    }
    int index = qualifiers.indexOf(lastParent);
    if (index >= 0 && qualifiers.get(index) instanceof ErlangLcExpression generator) {
      ErlangArgumentDefinition pattern = generator.getArgumentDefinition();
      if (pattern != null && PsiTreeUtil.isAncestor(pattern, place, false) && !processDeclarationRecursive(pattern, processor, state)) return false;
    }
    for (int i = (index >= 0 ? index : qualifiers.size()) - 1; i >= 0; i--) {
      if (!processDeclarationRecursive(qualifiers.get(i), processor, state)) return false;
    }
    // the earlier part of the template or the qualifier is already walked and its later part comes later than the place, so go on to the outer scopes
    return true;
  }

  @SuppressWarnings("UnusedParameters")
  public static boolean processDeclarations(@NotNull ErlangFunExpression o, @NotNull PsiScopeProcessor processor, @NotNull ResolveState state, PsiElement lastParent, @NotNull PsiElement place) {
    return true;
  }

  @SuppressWarnings("UnusedParameters")
  public static boolean processDeclarations(@NotNull ErlangCaseExpression o, @NotNull PsiScopeProcessor processor, @NotNull ResolveState state, PsiElement lastParent, @NotNull PsiElement place) {
    ErlangExpression head = o.getExpression();
    if (head != null && head != lastParent && !processDeclarationRecursive(head, processor, state, true)) return false;
    // neither the case head nor a clause sees variables bound in any clause of the same case
    if (lastParent != null) return true;
    List<ErlangCrClause> crClauseList = o.getCrClauseList();
    boolean result = true;
    for (ErlangCrClause c : crClauseList) {
      ErlangClauseBody clauseBody = c.getClauseBody();
      boolean found = clauseBody != null && !processDeclarationRecursive(clauseBody, processor, state);
      // a case met as an earlier sibling also exports the variables bound in its clause patterns
      ErlangArgumentDefinition pattern = c.getArgumentDefinition();
      if (!found && pattern != null) found = !processDeclarationRecursive(pattern, processor, state);
      result &= !found;
    }
    return result;
  }

  static boolean processReceiveDeclarations(@NotNull ErlangReceiveExpression o, @NotNull PsiScopeProcessor processor, @NotNull ResolveState state, boolean skipFunExpressions) {
    boolean result = true;
    for (ErlangCrClause c : o.getCrClauseList()) {
      ErlangClauseBody clauseBody = c.getClauseBody();
      boolean found = clauseBody != null && !processDeclarationRecursive(clauseBody, processor, state, skipFunExpressions);
      ErlangArgumentDefinition pattern = c.getArgumentDefinition();
      if (!found && pattern != null) found = !processDeclarationRecursive(pattern, processor, state, skipFunExpressions);
      result &= !found;
    }
    ErlangAfterClauseBody afterClause = o.getAfterClauseBody();
    if (afterClause != null) {
      ErlangClauseBody clauseBody = afterClause.getClauseBody();
      boolean found = clauseBody != null && !processDeclarationRecursive(clauseBody, processor, state, skipFunExpressions);
      ErlangExpression timeout = afterClause.getExpression();
      if (!found && timeout != null) found = !processDeclarationRecursive(timeout, processor, state, true);
      result &= !found;
    }
    return result;
  }

  @SuppressWarnings("UnusedParameters")
  public static boolean processDeclarations(@NotNull ErlangModule o, @NotNull PsiScopeProcessor processor, @NotNull ResolveState state, PsiElement lastParent, @NotNull PsiElement place) {
    return processDeclarationRecursive(o, processor, state);
  }

  private static boolean processDeclarationRecursive(ErlangCompositeElement o, @NotNull PsiScopeProcessor processor, @NotNull ResolveState state) {
    return processDeclarationRecursive(o, processor, state, false);
  }

  static boolean processDeclarationRecursive(ErlangCompositeElement o, @NotNull PsiScopeProcessor processor, @NotNull ResolveState state, boolean skipFunExpressions) {
    Queue<ErlangCompositeElement> queue = new LinkedList<>();
    queue.add(o);
    while (!queue.isEmpty()) {
      ErlangCompositeElement top = queue.remove();
      if (skipFunExpressions && top instanceof ErlangFunExpression) continue;
      if (top instanceof ErlangReceiveExpression receive && processor instanceof ErlangVarProcessor) {
        if (!processReceiveDeclarations(receive, processor, state, skipFunExpressions)) return false;
        continue;
      }
      if (!processor.execute(top, state)) return false;
      queue.addAll(PsiTreeUtil.getChildrenOfTypeAsList(top, ErlangCompositeElement.class));
    }
    return true;
  }

  static boolean inModule(PsiElement psiElement) {
    return PsiTreeUtil.getParentOfType(psiElement, ErlangModule.class) != null;
  }

  @NotNull
  public static Collection<ErlangFile> getIncludedFiles(@NotNull ErlangFile file) {
    Set<ErlangFile> includedFiles = new LinkedHashSet<>();
    addIncludedFiles(file, includedFiles);
    return includedFiles;
  }

  private static void addIncludedFiles(@NotNull ErlangFile erlangFile, @NotNull Set<ErlangFile> alreadyAdded) {
    for (ErlangFile f : getDirectlyIncludedFiles(erlangFile)) {
      if (alreadyAdded.add(f)) {
        addIncludedFiles(f, alreadyAdded);
      }
    }
  }

  @NotNull
  public static List<ErlangFile> getDirectlyIncludedFiles(@NotNull ErlangFile erlangFile) {
    List<ErlangFile> files = new SmartList<>();
    for (ErlangInclude include : erlangFile.getIncludes()) {
      files.addAll(getDirectlyIncludedFiles(include, erlangFile));
    }
    for (ErlangIncludeLib includeLib : erlangFile.getIncludeLibs()) {
      files.addAll(getDirectlyIncludedFiles(includeLib, erlangFile));
    }
    return files;
  }

  @NotNull
  public static List<ErlangFile> getDirectlyIncludedFiles(@NotNull ErlangIncludeLib includeLib, @NotNull ErlangFile erlangFile) {
    ErlangIncludeString includeString = includeLib.getIncludeStringSafe();
    String[] split = includeString != null ? StringUtil.unquoteString(includeString.getText()).split("/") : null;

    if (split != null && split.length >= 2) {
      String libName = split[0];
      String relativePath = StringUtil.join(split, 1, split.length, "/");
      Project project = includeLib.getProject();
      VirtualFile appDir = ErlangApplicationIndex.getApplicationDirectoryByName(libName, GlobalSearchScope.allScope(project));
      ErlangFile includedFile = getRelativeErlangFile(project, relativePath, appDir);
      if (includedFile != null) {
        return new SmartList<>(includedFile);
      }
    }
    //either include_lib does not specify a library, or it was not found, falling back to 'include' behaviour.
    return getDirectlyIncludedFiles(includeString, erlangFile);
  }

  @NotNull
  public static List<ErlangFile> getDirectlyIncludedFiles(@NotNull ErlangInclude include, @NotNull ErlangFile erlangFile) {
    ErlangIncludeString includeString = include.getIncludeStringSafe();
    return getDirectlyIncludedFiles(includeString, erlangFile);
  }

  @NotNull
  private static List<ErlangFile> getDirectlyIncludedFiles(@Nullable ErlangIncludeString includeString,
                                                           @NotNull ErlangFile erlangFile) {
    if (includeString == null) return ContainerUtil.emptyList();
    VirtualFile containingVirtualFile = erlangFile.getOriginalFile().getVirtualFile();
    VirtualFile parent = containingVirtualFile != null ? containingVirtualFile.getParent() : null;
    String relativePath = StringUtil.unquoteString(includeString.getText());
    Project project = erlangFile.getProject();
    ErlangFile relativeToDirectParent = getRelativeErlangFile(project, relativePath, parent);
    if (relativeToDirectParent != null) return new SmartList<>(relativeToDirectParent);
    //relative to direct parent include file was not found
    //let's search in include directories
    Module module = containingVirtualFile != null ? ModuleUtilCore.findModuleForFile(containingVirtualFile, project) : null;
    for (VirtualFile includeDir : ErlangIncludeDirectoryUtil.getIncludeDirectories(module)) {
      ErlangFile includedFile = getRelativeErlangFile(project, relativePath, includeDir);
      if (includedFile != null) return new SmartList<>(includedFile);
    }
    //TODO consider providing source roots functionality to small IDEs
    //files of the SDK and of libraries have no module and no include roots: search their OTP application (#459)
    boolean noModule = containingVirtualFile != null && module == null;
    if (ErlangSystemUtil.isSmallIde() || noModule && !DumbService.isDumb(project)) {
      VirtualFile appRoot = getContainingOtpAppRoot(project, parent);
      return getDirectlyIncludedFilesForSmallIde(project, relativePath, appRoot);
    }
    return ContainerUtil.emptyList();
  }

  @NotNull
  private static List<ErlangFile> getDirectlyIncludedFilesForSmallIde(@NotNull Project project, @NotNull String includeStringPath, @Nullable VirtualFile otpAppRoot) {
    if (otpAppRoot == null) return ContainerUtil.emptyList();
    VirtualFile otpIncludeDirectory = otpAppRoot.findChild("include");
    ErlangFile relativeToOtpIncludeDirectory = getRelativeErlangFile(project, includeStringPath, otpIncludeDirectory);
    if (relativeToOtpIncludeDirectory != null) return new SmartList<>(relativeToOtpIncludeDirectory);
    //we haven't found it in 'include' directory, let's try include paths listed in rebar.config
    ErlangFile rebarConfigPsi = RebarConfigUtil.getRebarConfig(project, otpAppRoot);
    if (rebarConfigPsi != null) {
      for(String includePath : ContainerUtil.reverse(RebarConfigUtil.getIncludePaths(rebarConfigPsi))) {
        VirtualFile includePathVirtualFile = VfsUtilCore.findRelativeFile(includePath, otpAppRoot);
        ErlangFile includedFile = getRelativeErlangFile(project, includeStringPath, includePathVirtualFile);
        if (includedFile != null) return new SmartList<>(includedFile);
      }
    }
    return ContainerUtil.emptyList();
  }

  @Nullable
  public static VirtualFile getContainingOtpAppRoot(@NotNull Project project, @Nullable final VirtualFile file) {
    if (file == null) return null;
    List<VirtualFile> containingOtpAppRoots = ErlangApplicationIndex.getApplicationDirectoriesContaining(project, file, GlobalSearchScope.allScope(project));
    //sort it in order to have longest path first
    ContainerUtil.sort(containingOtpAppRoots, (o1, o2) -> o2.getPath().length() - o1.getPath().length());
    return ContainerUtil.getFirstItem(containingOtpAppRoots);
  }

  public static void addDeclaredBehaviourModuleNames(@NotNull ErlangFile file, @NotNull Set<String> behaviourNames) {
    for (ErlangBehaviour behaviour : file.getBehaviours()) {
      ContainerUtil.addIfNotNull(behaviourNames, getName(behaviour));
    }
  }

  private static final Set<String> MS_TRANSFORM_MODULES = Set.of("ets", "dbg");
  private static final Set<String> MS_TRANSFORM_PSEUDO_FUNCTIONS = Set.of("object", "bindings");

  // object() and bindings() in the literal fun passed to ets:fun2ms/1 or dbg:fun2ms/1 are rewritten by ms_transform
  public static boolean isMsTransformPseudoFunctionCall(@NotNull PsiElement element, @NotNull String name, int arity) {
    if (!(element instanceof ErlangFunctionCallExpression) || arity != 0 || !MS_TRANSFORM_PSEUDO_FUNCTIONS.contains(name)) return false;
    ErlangFunExpression fun = PsiTreeUtil.getParentOfType(element, ErlangFunExpression.class);
    ErlangFunClauses clauses = fun != null ? fun.getFunClauses() : null;
    if (clauses == null || ContainerUtil.exists(clauses.getFunClauseList(), c -> c.getArgumentDefinition() != null)) return false;
    PsiElement argument = fun;
    while (argument.getParent() instanceof ErlangParenthesizedExpression) {
      argument = argument.getParent();
    }
    ErlangArgumentList arguments = ObjectUtils.tryCast(argument.getParent(), ErlangArgumentList.class);
    if (arguments == null || arguments.getExpressionList().size() != 1) return false;
    ErlangFunctionCallExpression call = ObjectUtils.tryCast(arguments.getParent(), ErlangFunctionCallExpression.class);
    ErlangGlobalFunctionCallExpression globalCall = call != null ? ObjectUtils.tryCast(call.getParent(), ErlangGlobalFunctionCallExpression.class) : null;
    PsiFile file = element.getContainingFile();
    return globalCall != null &&
           "fun2ms".equals(call.getName()) &&
           MS_TRANSFORM_MODULES.contains(getName(globalCall.getModuleRef().getQAtom())) &&
           file instanceof ErlangFile erlangFile &&
           isParseTransformDeclared(erlangFile, "ms_transform");
  }

  private static boolean isParseTransformDeclared(@NotNull ErlangFile file, @NotNull String parseTransform) {
    Set<String> parseTransforms = new HashSet<>();
    file.addDeclaredParseTransforms(parseTransforms);
    for (ErlangFile includedFile : getIncludedFiles(file)) {
      includedFile.addDeclaredParseTransforms(parseTransforms);
    }
    return parseTransforms.contains(parseTransform);
  }

  public static void extractParseTransforms(@NotNull ErlangListExpression list, @NotNull Set<String> parseTransforms) {
    for (ErlangExpression expr : list.getExpressionList()) {
      if (expr instanceof ErlangTupleExpression) {
        extractParseTransforms((ErlangTupleExpression) expr, parseTransforms);
      }
    }
  }

  public static void extractParseTransforms(@NotNull ErlangTupleExpression tuple, @NotNull Set<String> parseTransforms) {
    List<ErlangExpression> expressionList = tuple.getExpressionList();
    if (expressionList.size() != 2) return;
    ErlangExpression first = expressionList.getFirst();
    if (!"parse_transform".equals(getAtomName(first instanceof ErlangMaxExpression ? (ErlangMaxExpression) first : null))) return;
    ErlangExpression second = expressionList.get(1);
    String parseTransformModuleName = getAtomName(second instanceof ErlangMaxExpression ? (ErlangMaxExpression) second : null);
    ContainerUtil.addIfNotNull(parseTransforms, parseTransformModuleName);
  }

  @Nullable
  public static String getAtomName(@Nullable ErlangMaxExpression expression) {
    return expression != null ? getAtomName(expression.getQAtom()) : null;
  }

  @Nullable
  private static String getAtomName(@Nullable ErlangQAtom qAtom) {
    ErlangAtom atom = qAtom != null ? qAtom.getAtom() : null;
    return atom != null ? atom.getName() : null;
  }

  @Nullable
  private static ErlangFile getRelativeErlangFile(@NotNull Project project, @NotNull String relativePath, @Nullable VirtualFile parent) {
    VirtualFile relativeFile = VfsUtilCore.findRelativeFile(relativePath, parent);
    if (relativeFile == null) return null;
    PsiFile file = PsiManager.getInstance(project).findFile(relativeFile);
    return file instanceof ErlangFile ? (ErlangFile) file : null;
  }

  @NotNull
  static List<ErlangRecordDefinition> getErlangRecordFromIncludes(@NotNull ErlangFile containingFile, boolean forCompletion, String name) {
    List<ErlangRecordDefinition> fromIncludes = new SmartList<>();
    for (ErlangFile file : getIncludedFiles(containingFile)) {
      if (!forCompletion) {
        ContainerUtil.addIfNotNull(fromIncludes, file.getRecord(name));
      }
      else {
        fromIncludes.addAll(file.getRecords());
      }
    }
    return fromIncludes;
  }

  @Nullable
  static ErlangRecordDefinition resolveRecordFromModule(@Nullable ErlangModuleRef moduleRef, @NotNull String name) {
    return ContainerUtil.getFirstItem(getRecordsFromModule(moduleRef, false, name));
  }

  @Nullable
  static ErlangRecordDefinition resolveImportedRecord(@NotNull ErlangImportRecordAttribute importRecordAttribute, @NotNull String name) {
    ErlangRecordRefs recordRefs = importRecordAttribute.getRecordRefs();
    if (recordRefs == null || !containsRecordRef(recordRefs, name)) return null;
    return resolveRecordFromModule(importRecordAttribute.getModuleRef(), name);
  }

  @Nullable
  static ErlangRecordDefinition getImportedRecord(@NotNull ErlangFile containingFile, @NotNull String name) {
    return ContainerUtil.getFirstItem(getImportedRecords(containingFile, false, name));
  }

  @NotNull
  private static List<ErlangRecordDefinition> getImportedRecords(@NotNull ErlangFile containingFile, boolean forCompletion, @NotNull String name) {
    List<ErlangRecordDefinition> result = new SmartList<>();
    for (ErlangAttribute attribute : containingFile.getAttributes()) {
      ErlangImportRecordAttribute importRecordAttribute = attribute.getImportRecordAttribute();
      if (importRecordAttribute == null) continue;

      if (forCompletion) {
        ErlangRecordRefs recordRefs = importRecordAttribute.getRecordRefs();
        if (recordRefs == null) continue;

        for (ErlangRecordRef recordRef : recordRefs.getRecordRefList()) {
          String importedName = getName(recordRef.getQAtom());
          ContainerUtil.addIfNotNull(result, resolveRecordFromModule(importRecordAttribute.getModuleRef(), importedName));
        }
      }
      else {
        ContainerUtil.addIfNotNull(result, resolveImportedRecord(importRecordAttribute, name));
      }
    }
    return result;
  }

  @NotNull
  private static List<ErlangRecordDefinition> getRecordsFromModule(@Nullable ErlangModuleRef moduleRef, boolean forCompletion) {
    return getRecordsFromModule(moduleRef, forCompletion, "");
  }

  @NotNull
  private static List<ErlangRecordDefinition> getRecordsFromModule(@Nullable ErlangModuleRef moduleRef, boolean forCompletion, @NotNull String name) {
    ErlangFile file = resolveToFile(moduleRef);
    if (file == null) return Collections.emptyList();

    if (forCompletion) {
      List<ErlangRecordDefinition> exportedRecords = new SmartList<>();
      for (ErlangRecordDefinition record : ContainerUtil.concat(file.getRecords(), getErlangRecordFromIncludes(file, true, ""))) {
        if (isRecordExported(file, record.getName())) {
          exportedRecords.add(record);
        }
      }
      return exportedRecords;
    }

    ErlangRecordDefinition record = file.getRecord(name);
    if (record == null) {
      record = ContainerUtil.getFirstItem(getErlangRecordFromIncludes(file, false, name));
    }
    return record != null && isRecordExported(file, name) ? Collections.singletonList(record) : Collections.emptyList();
  }

  private static boolean isRecordExported(@NotNull ErlangFile file, @NotNull String name) {
    for (ErlangAttribute attribute : file.getAttributes()) {
      ErlangExportRecordAttribute exportRecordAttribute = attribute.getExportRecordAttribute();
      ErlangRecordRefs recordRefs = exportRecordAttribute != null ? exportRecordAttribute.getRecordRefs() : null;
      if (recordRefs != null && containsRecordRef(recordRefs, name)) {
        return true;
      }
    }
    return false;
  }

  private static boolean containsRecordRef(@NotNull ErlangRecordRefs recordRefs, @NotNull String name) {
    for (ErlangRecordRef recordRef : recordRefs.getRecordRefList()) {
      if (name.equals(getName(recordRef.getQAtom()))) {
        return true;
      }
    }
    return false;
  }

  @NotNull
  public static List<ErlangFunction> getErlangFunctionsFromIncludes(@NotNull ErlangFile containingFile, boolean forCompletion, @NotNull String name, int arity) {
    List<ErlangFunction> fromIncludes = new SmartList<>();
    for (ErlangFile file : getIncludedFiles(containingFile)) {
      if (!forCompletion) {
        ContainerUtil.addIfNotNull(fromIncludes, file.getFunction(name, arity));
      }
      else {
        fromIncludes.addAll(file.getFunctions());
      }
    }
    return fromIncludes;
  }

  @NotNull
  static List<ErlangImportFunction> getImportsFromIncludes(@NotNull ErlangFile containingFile, boolean forCompletion, @NotNull String name, int arity) {
    List<ErlangImportFunction> fromIncludes = new SmartList<>();
    for (ErlangFile file : getIncludedFiles(containingFile)) {
      if (!forCompletion) {
        ContainerUtil.addIfNotNull(fromIncludes, file.getImportedFunction(name, arity));
      }
      else {
        fromIncludes.addAll(file.getImportedFunctions());
      }
    }
    return fromIncludes;
  }

  @NotNull
  static List<ErlangMacrosDefinition> getErlangMacrosFromIncludes(@NotNull ErlangFile containingFile,
                                                                  boolean forCompletion,
                                                                  @NotNull String name) {
    List<ErlangMacrosDefinition> fromIncludes = new SmartList<>();
    for (ErlangFile file : getIncludedFiles(containingFile)) {
      if (!forCompletion) {
        ContainerUtil.addIfNotNull(fromIncludes, file.getMacros(name));
      }
      else {
        fromIncludes.addAll(file.getMacroses());
      }
    }
    return fromIncludes;
  }

  @NotNull
  static List<ErlangTypeDefinition> getErlangTypeFromIncludes(@NotNull ErlangFile containingFile, boolean forCompletion, @NotNull String name, int arity) {
    List<ErlangTypeDefinition> fromIncludes = new SmartList<>();
    for (ErlangFile file : getIncludedFiles(containingFile)) {
      if (!forCompletion) {
        ContainerUtil.addIfNotNull(fromIncludes, arity < 0 ? file.getType(name) : file.getType(name, arity));
      }
      else {
        fromIncludes.addAll(file.getTypes());
      }
    }
    return fromIncludes;
  }

  @NotNull
  public static PsiElement getNameIdentifier(@NotNull ErlangAtom atom) {
    PsiElement name = atom.getAtomName();
    return name != null ? name : atom;
  }

  @NotNull
  public static ErlangAtom setName(@NotNull ErlangAtom atom, @NotNull String newName) {
    String text = toAtomName(newName);
    assert text != null;
    ErlangAtom newAtom = ErlangElementFactory.createAtomFromText(atom.getProject(), text);
    return (ErlangAtom) atom.replace(newAtom);
  }

  @Nullable
  public static String toAtomName(@NotNull String maybeUnquotedAtomName) {
    ThreeState t = atomNameRequiresQuotes(maybeUnquotedAtomName);
    return t == ThreeState.YES ? '\'' + maybeUnquotedAtomName + '\'' : t == ThreeState.NO ? maybeUnquotedAtomName : null;
  }

  public static boolean needQuotation(@NotNull String atomName) {
    return atomNameRequiresQuotes(atomName) == ThreeState.YES;
  }

  @NotNull
  private static ThreeState atomNameRequiresQuotes(@NotNull String atomName) {
    try {
      //check if it's a regular atom
      Matcher matcher = ATOM_PATTERN.matcher(atomName);
      if (matcher.matches()) {
        return ThreeState.NO;
      }
      //check if it's a quoted atom name
      matcher = QUOTED_ATOM_NAME.matcher(atomName);
      if (matcher.matches()) {
        return ThreeState.YES;
      }
      //check if it's already quoted
      matcher = QUOTED_ATOM_NAME.matcher(StringUtil.unquoteString(atomName, '\''));
      if (matcher.matches()) {
        return ThreeState.NO;
      }
    }
    catch (StackOverflowError e) {
      return ThreeState.UNSURE;
    }
    return ThreeState.UNSURE;
  }

  @NotNull
  public static String getName(@NotNull ErlangAtom atom) {
    return atom.getNameIdentifier().getText();
  }

  @NotNull
  public static PsiElement getNameIdentifier(@NotNull ErlangMacrosDefinition o) {
    ErlangMacrosName macrosName = o.getMacrosName();
    return macrosName != null ? getNameIdentifier(macrosName) : o;
  }

  @NotNull
  public static PsiElement getNameIdentifier(@NotNull ErlangTypeDefinition o) {
    ErlangQAtom qAtom = o.getQAtom();
    return qAtom != null ? getNameIdentifier(qAtom) : o;
  }

  @NotNull
  public static PsiElement getNameIdentifier(@NotNull ErlangSpecification o) {
    ErlangFunTypeSigs sigs = o.getFunTypeSigs();
    return sigs != null ? getNameIdentifier(sigs.getSpecFun().getQAtom()) : o;
  }

  public static int getTextOffset(@NotNull ErlangTypeDefinition o) {
    if (o.getQAtom() == null) return 0;
    return getNameIdentifier(o).getTextOffset();
  }

  public static int getTextOffset(@NotNull ErlangMacrosDefinition o) {
    if (o.getMacrosName() == null) return 0;
    return getNameIdentifier(o).getTextOffset();
  }

  @NotNull
  public static String getName(@NotNull ErlangMacrosDefinition o) {
    return getNameImpl(o);
  }

  @NotNull
  public static PsiElement setName(@NotNull ErlangMacrosDefinition o, @NotNull String newName) {
    ErlangMacrosName macrosName = o.getMacrosName();
    if (macrosName != null) {
      setName(macrosName, newName);
    }
    return o;
  }

  public static void setName(@NotNull ErlangMacrosName macroName, @NotNull String newName) {
    PsiElement replacement = createMacroNameReplacement(macroName.getProject(), newName);
    if (macroName.getAtom() != null) {
      macroName.getAtom().replace(replacement);
    }
    else if (macroName.getVar() != null) {
      macroName.getVar().replace(replacement);
    }
    else {
      throw new AssertionError("Unexpected PSI structure");
    }
  }

  @NotNull
  private static PsiElement createMacroNameReplacement(@NotNull Project project, @NotNull String newName) {
    PsiElement replacement = ErlangMacroResolve.nameElement(project, newName);
    if (replacement != null) return replacement;
    throw new AssertionError("Cannot create macro name replacement");
  }

  @NotNull
  public static String getName(@NotNull ErlangBehaviour o) {
    ErlangBehaviourStub stub = ObjectUtils.tryCast(o.getStub(), ErlangBehaviourStub.class);
    if (stub != null) return StringUtil.notNullize(stub.getName());

    ErlangModuleRef moduleRef = o.getModuleRef();
    ErlangQAtom atom = moduleRef != null ? moduleRef.getQAtom() : null;
    return atom == null ? "" : getName(atom);
  }

  @NotNull
  private static List<ErlangFunction> getExternalFunctionForCompletion(@NotNull Project project,
                                                                       @NotNull String moduleName) {
    List<ErlangFunction> result = new SmartList<>();
    List<ErlangFile> erlangModules = ErlangModuleIndex.getFilesByName(project, moduleName, GlobalSearchScope.allScope(project));
    for (ErlangFile file : erlangModules) {
      result.addAll(file.getExportedFunctions());
    }
    return result;
  }

  public static boolean inFunction(@Nullable PsiElement position) {
    return PsiTreeUtil.getParentOfType(position, ErlangFunction.class) != null;
  }

  @NotNull
  public static String getName(@NotNull ErlangTypedExpr o) {
    return getNameIdentifier(o).getText();
  }

  @NotNull
  public static PsiElement setName(@NotNull ErlangTypedExpr o, String newName) {
    ErlangQAtom qAtom = o.getQAtom();
    renameQAtom(qAtom, newName);
    return o;
  }

  @NotNull
  public static PsiElement getNameIdentifier(@NotNull ErlangTypedExpr o) {
    return getNameIdentifier(o.getQAtom());
  }

  @NotNull
  public static String getName(@NotNull ErlangAtomAttribute o) {
    return o.getAtomName().getText();
  }

  public static int getTextOffset(@NotNull ErlangTypedExpr o) {
    return o.getNameIdentifier().getTextOffset();
  }

  @Nullable
  public static PsiReference getReference(@NotNull ErlangSpecFun o) {
    ErlangQAtom atom = o.getQAtom();
    ErlangModuleRef moduleRef = PsiTreeUtil.getPrevSiblingOfType(o, ErlangModuleRef.class);
    Integer arity = getArity(o);

    if (arity != null) {
      return new ErlangFunctionReferenceImpl(o, atom, moduleRef == null ? null : moduleRef.getQAtom(), arity);
    }
    return null;
  }

  @Nullable
  private static Integer getArity(@NotNull ErlangSpecFun o) {
    PsiElement integer = o.getInteger();
    Integer arity = null;
    if (integer != null) arity = getArity(integer);
    ErlangTypeSig sigs = PsiTreeUtil.getNextSiblingOfType(o, ErlangTypeSig.class);
    if (arity == null && sigs != null) arity = sigs.getFunType().getFunTypeArguments().getTypeList().size();
    return arity;
  }

  @Nullable
  public static ErlangFunTypeSigs getSignature(@Nullable ErlangSpecification o) {
    if (o == null) return null;
    ErlangFunTypeSigsBraces sigsBraces = o.getFunTypeSigsBraces();
    if (sigsBraces != null) {
      return sigsBraces.getFunTypeSigs();
    }
    return o.getFunTypeSigs();
  }

  @NotNull
  public static ItemPresentation getPresentation(@NotNull final ErlangFunction o) {
    return new ItemPresentation() {
      @NotNull
      @Override
      public String getPresentableText() {
        return createFunctionPresentation(o);
      }

      @NotNull
      @Override
      public String getLocationString() {
        return o.getContainingFile().getName();
      }

      @NotNull
      @Override
      public Icon getIcon(boolean b) {
        return o.getIcon(0);
      }
    };
  }

  @NotNull
  public static String createFunctionPresentation(@NotNull ErlangAtomWithArityExpression function) {
    return createFunctionPresentation(getName(function.getQAtom()), getArity(function.getInteger()));
  }

  @NotNull
  public static String createFunctionClausePresentation(@NotNull ErlangFunctionClause clause) {
    return createFunctionPresentation(getName(clause.getQAtom()), calculateFunctionClauseArity(clause));
  }

  @NotNull
  public static String createFunctionPresentation(@NotNull ErlangFunction function) {
    return createFunctionPresentation(function.getName(), function.getArity());
  }

  @NotNull
  public static String createFunctionPresentation(@NotNull ErlangImportFunction function) {
    return createFunctionPresentation(getName(function), getArity(function));
  }

  @NotNull
  public static String createFunctionPresentation(@NotNull String functionName, int arity) {
    return toAtomName(functionName) + "/" + arity;
  }

  /** The name as a function head or a local call writes it: a reserved word such as {@code case} gets quotes. */
  @NotNull
  public static String toFunctionNameText(@NotNull String functionName) {
    if (RESERVED_WORDS.contains(functionName)) return '\'' + functionName + '\'';
    return Objects.requireNonNullElse(toAtomName(functionName), functionName);
  }

  @NotNull
  public static String createFunctionNameTextPresentation(@NotNull String functionName, int arity) {
    return toFunctionNameText(functionName) + "/" + arity;
  }

  @NotNull
  public static String getQualifiedFunctionName(@NotNull ErlangFunction function) {
    PsiFile file = function.getContainingFile();
    ErlangFile erlangFile = file instanceof ErlangFile ? (ErlangFile) file : null;
    ErlangModule module = erlangFile != null ? erlangFile.getModule() : null;
    return module != null ? module.getName() + ":" + function.getName() : function.getName();
  }

  @NotNull
  public static String createFunctionPresentationFromCallbackSpec(@NotNull ErlangCallbackSpec spec) {
    ErlangFunTypeSigs funTypeSigs = getFunTypeSigs(spec);
    String funName = getCallbackSpecName(spec);

    List<ErlangTypeSig> typeSigList = funTypeSigs != null ? funTypeSigs.getTypeSigList() : null;
    ErlangTypeSig first = ContainerUtil.getFirstItem(typeSigList);
    int arity = first != null ? first.getFunType().getFunTypeArguments().getTypeList().size() : 0;

    return funName + "/" + arity;
  }

  @NotNull
  public static String createTypePresentation(@NotNull ErlangTypeDefinition type) {
    return type.getName() + "/" + getArity(type);
  }

  @NotNull
  @SuppressWarnings("UnusedParameters")
  public static Icon getIcon(@NotNull ErlangFunction o, int flags) {
    return ErlangIcons.FUNCTION;
  }

  public static boolean isRecursiveCall(PsiElement element, ErlangFunction function) {
    return Comparing.equal(PsiTreeUtil.getParentOfType(element, ErlangFunction.class), function);
  }

  public static boolean isEunitTestFile(@NotNull ErlangFile file) {
    VirtualFile virtualFile = file.getVirtualFile();
    String withoutExtension = virtualFile != null ? virtualFile.getNameWithoutExtension() : "";
    return (StringUtil.endsWith(withoutExtension, "_test") || StringUtil.endsWith(withoutExtension, "_tests")) && isEunitImported(file);
  }

  public static boolean isEunitTestFunction(@NotNull ErlangFunction function) {
    String name = function.getName();
    return isEunitTestFunctionName(name) || isEunitTestGeneratorFunctionName(name);
  }

  private static boolean isEunitTestFunctionName(@NotNull String functionName) {
    return StringUtil.endsWith(functionName, "_test");
  }

  public static boolean isEunitTestGeneratorFunctionName(@NotNull String functionName) {
    return StringUtil.endsWith(functionName, "_test_");
  }

  public static boolean isEunitImported(@NotNull ErlangFile file) {
    return isEunitDirectlyImported(file) ||
           ContainerUtil.find(getIncludedFiles(file), ErlangPsiImplUtil::isEunitDirectlyImported) != null;
  }

  private static boolean isEunitDirectlyImported(@NotNull ErlangFile file) {
    List<ErlangIncludeLib> includes = file.getIncludeLibs();
    for (ErlangIncludeLib include : includes) {
      ErlangIncludeString string = include.getIncludeStringSafe();
      if (string != null && StringUtil.equals(StringUtil.unquoteString(string.getText()), "eunit/include/eunit.hrl")) {
        return true;
      }
    }
    // eunit.hrl declares this parse transform, so a file that includes it with -include counts too
    Set<String> parseTransforms = new HashSet<>();
    file.addDeclaredParseTransforms(parseTransforms);
    return parseTransforms.contains("eunit_autoexport");
  }

  @NotNull
  public static SearchScope getUseScope(@NotNull ErlangQVarImpl o) {
    ErlangFunction function = PsiTreeUtil.getParentOfType(o, ErlangFunction.class, true);
    if (function != null) {
      return new LocalSearchScope(function);
    }
    return ResolveScopeManager.getElementUseScope(o);
  }

  @NotNull
  public static String getName(@NotNull ErlangTypeDefinition o) {
    return getNameImpl(o);
  }

  @Nullable
  public static ErlangSpecification findSpecification(@Nullable ErlangFunction function) {
    ErlangFile file = ObjectUtils.tryCast(function != null ? function.getContainingFile() : null, ErlangFile.class);
    if (file != null) {
      for (ErlangSpecification spec : file.getSpecifications()) {
        if (isSpecificationOf(spec, function)) return spec;
      }
    }
    return null;
  }

  public static boolean isSpecificationOf(@NotNull ErlangSpecification spec, @NotNull ErlangFunction function) {
    if (function.getArity() != spec.getArity()) return false;
    String name = function.getName();
    String specName = spec.getName();
    if (name.equals(specName)) return true;
    return specName.isEmpty() && name.startsWith("?") && function.getAtomName().getMacros() != null &&
           name.equals(getMacroSpecFunName(spec));
  }

  @Nullable
  private static String getMacroSpecFunName(@NotNull ErlangSpecification spec) {
    ErlangFunTypeSigs signature = getSignature(spec);
    ErlangQAtom qAtom = signature != null ? signature.getSpecFun().getQAtom() : null;
    return qAtom != null && qAtom.getMacros() != null ? getName(qAtom) : null;
  }

  public static boolean notFromPreviousFunction(@NotNull PsiElement spec, @Nullable ErlangFunction prevFunction) {
    return prevFunction == null || spec.getTextOffset() > prevFunction.getTextOffset();
  }

  @SuppressWarnings("UnusedParameters")
  public static boolean isValidHost(@NotNull ErlangStringLiteral o) {
    return true;
  }

  @NotNull
  public static ErlangStringLiteral updateText(@NotNull ErlangStringLiteral o, @NotNull String text) {
    ErlangExpression expression = ErlangElementFactory.createExpressionFromText(o.getProject(), text);
    return (ErlangStringLiteralImpl)o.replace(expression);
  }

  @NotNull
  public static ErlangStringLiteralEscaper createLiteralTextEscaper(@NotNull ErlangStringLiteral o) {
    return new ErlangStringLiteralEscaper(o);
  }

  @Nullable
  public static ErlangQAtom getQAtom(@Nullable ErlangColonQualifiedExpression colonQualifier) {
    ErlangExpression firstExpression = colonQualifier == null ? null : ContainerUtil.getFirstItem(colonQualifier.getExpressionList());
    return firstExpression instanceof ErlangMaxExpression ? ((ErlangMaxExpression) firstExpression).getQAtom() : null;
  }

  @Nullable
  public static String getCallbackSpecName(@NotNull ErlangCallbackSpec spec) {
    ErlangQAtom atom = getCallbackAtom(spec);
    return atom != null ? atom.getText() : null;
  }

  public static int getCallbackSpecArity(@NotNull ErlangCallbackSpec spec) {
    ErlangFunTypeSigs sigs = getFunTypeSigs(spec);
    ErlangSpecFun fun = sigs != null ? sigs.getSpecFun() : null;
    Integer arity = fun != null ? getArity(fun) : null;
    return arity != null ? arity : -1;
  }

  @NotNull
  public static String getExportFunctionName(@NotNull ErlangExportFunction exportFunction) {
    return getNameIdentifier(exportFunction.getQAtom()).getText();
  }

  @Nullable
  private static ErlangQAtom getCallbackAtom(@NotNull ErlangCallbackSpec spec) {
    ErlangFunTypeSigs funTypeSigs = getFunTypeSigs(spec);
    ErlangSpecFun specFun = funTypeSigs != null ? funTypeSigs.getSpecFun() : null;
    return specFun != null ? specFun.getQAtom() : null;
  }

  @Nullable
  private static ErlangFunTypeSigs getFunTypeSigs(@NotNull ErlangCallbackSpec spec) {
    ErlangFunTypeSigs funTypeSigs = spec.getFunTypeSigs();
    if (funTypeSigs == null) {
      ErlangFunTypeSigsBraces braces = spec.getFunTypeSigsBraces();
      funTypeSigs = braces != null ? braces.getFunTypeSigs() : null;
    }
    return funTypeSigs;
  }

  @NotNull
  public static List<ErlangType> getCallBackSpecArguments(@NotNull ErlangCallbackSpec spec) {
    ErlangFunTypeSigs funTypeSigs = getFunTypeSigs(spec);
    List<ErlangTypeSig> typeSigList = funTypeSigs != null ? funTypeSigs.getTypeSigList() : ContainerUtil.emptyList();
    ErlangTypeSig typeSig = ContainerUtil.getFirstItem(typeSigList);
    ErlangFunType funType = typeSig != null ? typeSig.getFunType() : null;
    ErlangFunTypeArguments arguments = funType != null ? funType.getFunTypeArguments() : null;
    return arguments != null ? arguments.getTypeList() : ContainerUtil.emptyList();
  }

  public static boolean isPrivateFunction(@NotNull PsiFile containingFile, @NotNull ErlangFunction function) {
    boolean exportAll = containingFile instanceof ErlangFile && ((ErlangFile) containingFile).isExportedAll();
    if (exportAll) return false;
    return containingFile instanceof ErlangFile && !((ErlangFile) containingFile).getExportedFunctions().contains(function);
  }

  public static int getExpressionPrecedence(@Nullable PsiElement element) {
    if (element instanceof ErlangCatchExpression) return 0;
    if (element instanceof ErlangAssignmentExpression) return 1;
    if (element instanceof ErlangSendExpression) return 2;
    if (element instanceof ErlangOrelseExpression) return 3;
    if (element instanceof ErlangAndalsoExpression) return 4;
    if (element instanceof ErlangCompOpExpression) return 5;
    if (element instanceof ErlangListOpExpression) return 6;
    if (element instanceof ErlangAdditiveExpression) return 7;
    if (element instanceof ErlangMultiplicativeExpression) return 8;
    if (element instanceof ErlangPrefixExpression) return 9;
    if (element instanceof ErlangColonQualifiedExpression) return 10;
    if (element instanceof ErlangFunctionCallExpression
      || element instanceof ErlangGlobalFunctionCallExpression
      || element instanceof ErlangGenericFunctionCallExpression
      || element instanceof ErlangAnonymousCallExpression
      || element instanceof ErlangRecordExpression
      || element instanceof ErlangQualifiedExpression) return 11;
    if (element instanceof ErlangMaxExpression
      || element instanceof ErlangTupleExpression
      || element instanceof ErlangListExpression
      || element instanceof ErlangCaseExpression
      || element instanceof ErlangIfExpression
      || element instanceof ErlangListComprehension
      || element instanceof ErlangReceiveExpression
      || element instanceof ErlangFunExpression
      || element instanceof ErlangTryExpression
      || element instanceof ErlangBinaryExpression
      || element instanceof ErlangBeginEndExpression
      ) return 12;
    if (element instanceof ErlangParenthesizedExpression) return 13;
    return -1;
  }

  @NotNull
  public static ErlangExpression getOutermostParenthesizedExpression(@NotNull ErlangExpression expression) {
    while (expression.getParent() instanceof ErlangParenthesizedExpression parent) {
      if (!expression.isEquivalentTo(parent.getExpression())) break;
      expression = parent;
    }

    return expression;
  }

  @Nullable
  public static ErlangExpression getNotParenthesizedExpression(@Nullable ErlangExpression expression) {
    while (expression instanceof ErlangParenthesizedExpression) {
      expression = ((ErlangParenthesizedExpression) expression).getExpression();
    }
    return expression;
  }

  @NotNull
  public static ErlangExpression wrapWithParentheses(@NotNull ErlangExpression expression) {
    return ErlangElementFactory.createExpressionFromText(expression.getProject(), "(" + expression.getText() + ")");
  }

  @Nullable
  public static ErlangFunExpression findFunExpression(@NotNull ErlangFunction function, final int funExpressionNumber) {
    final Ref<ErlangFunExpression> result = new Ref<>();
    final Ref<Integer> currentFunExpressionNumber = new Ref<>(0);
    function.accept(new ErlangRecursiveVisitor() {
      @Override
      public void visitFunExpression(@NotNull ErlangFunExpression funExpression) {
        if (funExpressionNumber == currentFunExpressionNumber.get()) {
          result.set(funExpression);
        }
        currentFunExpressionNumber.set(currentFunExpressionNumber.get() + 1);
        super.visitFunExpression(funExpression);
      }
    });
    return result.get();
  }

  public static PsiElementPattern.Capture<ErlangQAtom> secondAtomInIsRecord() {
    return psiElement(ErlangQAtom.class).with(inIsRecord(1));
  }

  @NotNull
  public static <T extends PsiElement >ErlangFunctionCallArgument<T> inIsRecord(int position) {
    return new ErlangFunctionCallArgument<>("erlang", "is_record", 2, position);
  }

  public static boolean isExported(@NotNull ErlangFunction o) {
    ErlangFunctionStub stub = o.getStub();
    if (stub != null) return stub.isExported();

    PsiFile file = o.getContainingFile();
    String signature = o.getName() + "/" + o.getArity();
    return file instanceof ErlangFile && ((ErlangFile) file).isExported(signature);
  }

  public static boolean isOptional(@NotNull ErlangCallbackSpec spec) {
    ErlangCallbackSpecStub stub = spec.getStub();
    if (stub != null) return stub.isOptional();

    String specName = getCallbackSpecName(spec);
    if (specName == null) {
      return false;
    }

    ErlangFile file = Objects.requireNonNull(ObjectUtils.tryCast(spec.getContainingFile(), ErlangFile.class));
    int specArity = getCallBackSpecArguments(spec).size();

    for (ErlangCallbackFunction callback : file.getOptionalCallbacks()) {
      ErlangAtom functionNameAtom = callback.getQAtom().getAtom();
      String functionName = functionNameAtom != null ? getName(functionNameAtom) : null;
      if (specName.equals(functionName) && specArity == getArity(callback.getInteger())) {
        return true;
      }
    }
    return false;
  }

  @Nullable
  public static ErlangIncludeString getIncludeStringSafe(@NotNull ErlangInclude o) {
    ErlangIncludeStub stub = o.getStub();
    if (stub != null) return stub.getIncludeString();
    return o.getIncludeString();
  }

  @Nullable
  public static ErlangIncludeString getIncludeStringSafe(@NotNull ErlangIncludeLib o) {
    ErlangIncludeLibStub stub = o.getStub();
    if (stub != null) return stub.getIncludeString();
    return o.getIncludeString();
  }

  @NotNull
  public static ErlangFunctionReferenceImpl createFunctionReference(@NotNull ErlangQAtom atom) {
    ErlangFunctionCallExpression call = PsiTreeUtil.getParentOfType(atom, ErlangFunctionCallExpression.class);
    if (call != null) {
      int position = getPositionInFunctionCall(call, atom);
      List<ErlangExpression> expressions = call.getArgumentList().getExpressionList();
      if (position > 0 && position + 1 < expressions.size()) {
        ErlangMaxExpression module = ObjectUtils.tryCast(expressions.get(position - 1), ErlangMaxExpression.class);
        ErlangListExpression list = ObjectUtils.tryCast(expressions.get(position + 1), ErlangListExpression.class);
        ErlangQAtom moduleAtom = module != null ? module.getQAtom() : null;
        int arity = list != null ? list.getExpressionList().size() : -1;
        return new ErlangFunctionReferenceImpl(atom, atom, moduleAtom, arity);
      }
    }
    return new ErlangFunctionReferenceImpl(atom, atom, null, -1);
  }

  public static boolean isWhitespaceOrComment(@NotNull PsiElement element) {
    return isWhitespaceOrComment(element.getNode());
  }

  public static boolean isWhitespaceOrComment(@NotNull ASTNode node) {
    IElementType elementType = node.getElementType();
    return ErlangParserDefinition.WS.contains(elementType) ||
           ErlangParserDefinition.COMMENTS.contains(elementType);
  }

  public static boolean is(@Nullable PsiElement element, IElementType type) {
    return element != null && element.getNode().getElementType() == type;
  }

  @NotNull
  public static TextRange getTextRangeForReference(@NotNull ErlangQAtom qAtom) {
    return getTextRangeForReference(qAtom, qAtom);
  }

  @NotNull
  public static TextRange getTextRangeForReference(@NotNull PsiElement owner, @NotNull ErlangQAtom qAtom) {
    return rangeInParent(owner.getTextRange(), getNameIdentifier(qAtom).getTextRange());
  }

  @NotNull
  public static TextRange getTextRangeForReference(@NotNull PsiElement owner, @NotNull ErlangMacrosName macroName) {
    return rangeInParent(owner.getTextRange(), getNameIdentifier(macroName).getTextRange());
  }

  @NotNull
  private static TextRange rangeInParent(@NotNull TextRange parent, @NotNull TextRange child) {
    int start = child.getStartOffset() - parent.getStartOffset();
    return TextRange.create(start, start + child.getLength());
  }

  @NotNull
  private static String getNameImpl(@NotNull ErlangNamedElement namedElement) {
    if (namedElement instanceof StubBasedPsiElement) {
      String fromStub = getNameFromStub((StubBasedPsiElement<?>)namedElement);
      if (fromStub != null) return fromStub;
    }
    PsiElement nameIdentifier = namedElement.getNameIdentifier();
    return nameIdentifier != null ? nameIdentifier.getText() : "";
  }

  @Nullable
  private static String getNameFromStub(@NotNull StubBasedPsiElement<?> element) {
    NamedStubBase<?> stub = ObjectUtils.tryCast(element.getStub(), NamedStubBase.class);
    return stub != null ? StringUtil.notNullize(stub.getName()) : null;
  }

  // the name of a clause of a named fun, like the second Loop in `fun Loop(0) -> ok; Loop(_) -> ok end`
  public static boolean isNamedFunClauseName(@NotNull PsiElement element) {
    ErlangArgumentDefinition definition = PsiTreeUtil.getParentOfType(element, ErlangArgumentDefinition.class);
    return definition != null
           && definition.getParent() instanceof ErlangFunClause clause
           && clause.getArgumentDefinition() == definition;
  }

  public static boolean fromTheSameCaseExpression(@NotNull PsiElement origin, @NotNull PsiElement element) {
    if (element instanceof ErlangQVar && Objects.equals(origin.getText(), element.getText())) {
      ErlangCompositeElement cr2 = PsiTreeUtil.getParentOfType(element, ErlangCrClause.class);
      ErlangCompositeElement cr1 = PsiTreeUtil.getParentOfType(origin, ErlangCrClause.class);
      if (cr1 != null && cr2 != null) {
        ErlangCaseExpression ce1 = PsiTreeUtil.getParentOfType(element, ErlangCaseExpression.class);
        ErlangCaseExpression ce2 = PsiTreeUtil.getParentOfType(origin, ErlangCaseExpression.class);
        if (ce1 != null && ce1 == ce2 && Comparing.equal(bindingScope(element), bindingScope(origin))) return true;
      }
      ErlangReceiveExpression re1 = receiveBindingScope(element);
      if (re1 != null && re1 == receiveBindingScope(origin)) return true;
    }
    return false;
  }

  // a fun clause, a try clause, a non-case cr clause, an after clause or a comprehension below the case starts a new scope;
  // a variable that resolves is in the scope of the variable it resolves to
  @Nullable
  private static PsiElement bindingScope(@NotNull PsiElement variable) {
    PsiElement target = resolveVariableTarget(variable);
    for (PsiElement e = target.getParent(); e != null; e = e.getParent()) {
      if (e instanceof ErlangCaseExpression || e instanceof ErlangFunClause || e instanceof ErlangTryClause
          || e instanceof ErlangListComprehension) return e;
      if (e instanceof ErlangCrClause || e instanceof ErlangAfterClauseBody) {
        PsiElement parent = e.getParent();
        if (parent instanceof ErlangCaseExpression
            || parent instanceof ErlangReceiveExpression receive && isExportedFromReceive(receive, target.getText())) continue;
        return e;
      }
    }
    return null;
  }

  @Nullable
  private static ErlangReceiveExpression receiveBindingScope(@NotNull PsiElement variable) {
    PsiElement target = resolveVariableTarget(variable);
    String name = target.getText();
    ErlangReceiveExpression exportedReceive = null;
    for (PsiElement e = target.getParent(); e != null; e = e.getParent()) {
      if (e instanceof ErlangReceiveExpression receive) {
        if (!isExportedFromReceive(receive, name)) return exportedReceive;
        exportedReceive = receive;
      }
      else if (e instanceof ErlangFunClause || e instanceof ErlangTryClause || e instanceof ErlangListComprehension
               || e instanceof ErlangCrClause && (e.getParent() instanceof ErlangTryExpression || e.getParent() instanceof ErlangMaybeExpression)) {
        return exportedReceive;
      }
    }
    return exportedReceive;
  }

  @NotNull
  private static PsiElement resolveVariableTarget(@NotNull PsiElement variable) {
    PsiReference reference = variable.getReference();
    PsiElement binding = reference != null ? reference.resolve() : null;
    return binding instanceof ErlangQVar ? binding : variable;
  }

  private static boolean isExportedFromReceive(@NotNull ErlangReceiveExpression receive, @NotNull String name) {
    Map<String, Boolean> cache = CachedValuesManager.getCachedValue(receive, () ->
      CachedValueProvider.Result.create(new ConcurrentHashMap<>(), receive.getContainingFile()));
    return cache.computeIfAbsent(name, varName -> computeExportedFromReceive(receive, varName));
  }

  private static boolean computeExportedFromReceive(@NotNull ErlangReceiveExpression receive, @NotNull String name) {
    for (PsiElement current = receive; current != null; ) {
      PsiElement parent = current.getParent();
      if (parent == null || parent instanceof PsiFile) break;
      if (parent instanceof ErlangFakeBinaryExpression match && ErlangVarProcessor.isEvaluatedMatch(match)
          && match.getRight() == current && match.getLeft() != null
          && containsReferenceInto(match.getLeft(), receive, name)) return true;
      if (current instanceof ErlangCrClause && !(parent instanceof ErlangCaseExpression || parent instanceof ErlangReceiveExpression)) break;
      if (current instanceof ErlangCrClause || current instanceof ErlangIfClause || current instanceof ErlangAfterClauseBody) {
        current = parent;
        continue;
      }
      if (parent instanceof ErlangListComprehension lc) {
        for (PsiElement child = lc.getFirstChild(); child != null && child.getNode().getElementType() != ErlangTypes.ERL_OR_OR; child = child.getNextSibling()) {
          if (child != current && child instanceof ErlangCompositeElement && containsReferenceInto(child, receive, name)) return true;
        }
      }
      for (PsiElement sibling = current.getNextSibling(); sibling != null; sibling = sibling.getNextSibling()) {
        ProgressManager.checkCanceled();
        if (sibling instanceof ErlangCompositeElement && containsReferenceInto(sibling, receive, name)) return true;
      }
      if (parent instanceof ErlangClauseBody) {
        PsiElement owner = parent.getParent();
        if (owner instanceof ErlangCrClause || owner instanceof ErlangIfClause || owner instanceof ErlangAfterClauseBody) {
          current = owner;
          continue;
        }
        break;
      }
      if (parent instanceof ErlangFunctionClause || parent instanceof ErlangFunClause || parent instanceof ErlangTryClause
          || parent instanceof ErlangTryExpression || parent instanceof ErlangMaybeExpression
          || parent instanceof ErlangListComprehension || parent instanceof ErlangMacrosDefinition
          || parent instanceof ErlangRecordDefinition) break;
      current = parent;
    }
    return false;
  }

  private static boolean containsReferenceInto(@NotNull PsiElement root, @NotNull ErlangReceiveExpression receive, @NotNull String name) {
    for (ErlangQVar var : PsiTreeUtil.findChildrenOfAnyType(root, false, ErlangQVar.class)) {
      ProgressManager.checkCanceled();
      if (!name.equals(var.getText())) continue;
      PsiReference ref = var.getReference();
      if (ref instanceof PsiPolyVariantReference poly) {
        for (ResolveResult result : poly.multiResolve(false)) {
          PsiElement resolved = result.getElement();
          if (resolved != null && PsiTreeUtil.isAncestor(receive, resolved, false)) return true;
        }
      }
    }
    return false;
  }

  public static class ErlangFunctionCallArgumentBase<T extends PsiElement> extends PatternCondition<T> {
    protected ErlangFunctionCallArgumentBase(@Nullable String debugMethodName) {
      super(debugMethodName);
    }

    @Override
    public boolean accepts(@NotNull T element, ProcessingContext context) {
      ErlangFunctionCallExpression call = PsiTreeUtil.getParentOfType(element, ErlangFunctionCallExpression.class);
      int position = call != null ? getPositionInFunctionCall(call, element) : -1;
      return call != null && position != -1 && acceptsArgument(call, position);
    }

    protected boolean acceptsArgument(@NotNull ErlangFunctionCallExpression call, int position) {
      return true;
    }
  }

  public static class ErlangFunctionCallQAtomArgument extends ErlangFunctionCallArgumentBase<ErlangQAtom> {
    protected ErlangFunctionCallQAtomArgument(@Nullable String debugMethodName) {
      super(debugMethodName);
    }

    @Override
    protected final boolean acceptsArgument(@NotNull ErlangFunctionCallExpression call, int position) {
      ErlangExpression arg = call.getArgumentList().getExpressionList().get(position);
      return arg instanceof ErlangMaxExpression &&
             ((ErlangMaxExpression) arg).getQAtom() != null &&
             acceptsAtomArgument(call, position);
    }

    protected boolean acceptsAtomArgument(@NotNull ErlangFunctionCallExpression call, int position) {
      return true;
    }
  }

  public static class ErlangFunctionCallArgument<T extends PsiElement> extends ErlangFunctionCallArgumentBase<T> {
    @NotNull
    private final String myFunName;
    @NotNull
    private final String myModule;
    private final int myArity;
    private final int myPosition;

    public ErlangFunctionCallArgument(@NotNull String module, @NotNull String funName, int arity, int position) {
      super("functionCallArgument");
      myFunName = funName;
      myModule = module;
      myArity = arity;
      myPosition = position;
    }

    @Override
    public boolean acceptsArgument(@NotNull ErlangFunctionCallExpression call, int position) {
      if (position != myPosition) return false;

      if (!(call.getReference() instanceof ErlangFunctionReferenceImpl reference)) return false;
      ResolveResult[] variants = reference.multiResolve(true);
      for (ResolveResult variant : variants) {
        if (isExpectedFunction(ObjectUtils.tryCast(variant.getElement(), ErlangFunction.class))) {
          return true;
        }
      }
      return false;
    }

    private boolean isExpectedFunction(@Nullable ErlangFunction function) {
      PsiFile file = function != null ? function.getContainingFile() : null;
      ErlangFile containingFile = ObjectUtils.tryCast(file, ErlangFile.class);
      ErlangModule module = containingFile != null ? containingFile.getModule() : null;
      String moduleName = module != null ? module.getName() : null;
      return myModule.equals(moduleName) && myFunName.equals(function.getName()) && myArity == getArity(function);
    }
  }

  public static class ErlangFunctionCallModuleArgument extends ErlangFunctionCallQAtomArgument {
    public ErlangFunctionCallModuleArgument() {
      super("functionCallModuleArgument");
    }

    @Override
    public boolean acceptsAtomArgument(@NotNull ErlangFunctionCallExpression call, int position) {
      return isModuleParameter(call, position);
    }

    static boolean isModuleParameter(@NotNull ErlangFunctionCallExpression call, int position) {
      ErlangFunTypeSigs signature = getSignature(findSpecification(resolveToFunction(call)));
      if (signature == null) return false;

      for (ErlangTypeSig typeSig : signature.getTypeSigList()) {
        List<ErlangType> types = typeSig.getFunType().getFunTypeArguments().getTypeList();
        if (types.size() <= position) continue;
        ErlangType type = types.get(position);
        ErlangQVar typeVar = type.getQVar();
        if (typeVar != null) type = getType(typeVar, typeSig.getTypeSigGuard());
        if (isModule(type)) return true;
      }
      return false;
    }

    @Nullable
    private static ErlangType getType(@NotNull ErlangQVar typeVar, @Nullable ErlangTypeSigGuard sigGuard) {
      if (sigGuard == null) return null;
      for (ErlangTypeGuard guard : sigGuard.getTypeGuardList()) {
        for (ErlangType topType : guard.getTypeList()) {
          ErlangQVar var = topType.getQVar();
          if (var != null && typeVar.getName().equals(var.getName()) && topType.getType() != null) {
            return topType.getType();
          }
        }
      }
      return null;
    }

    private static boolean isModule(@Nullable ErlangType type) {
      ErlangTypeRef ref = type != null ? type.getTypeRef() : null;
      ErlangAtom atom = ref != null ? ref.getQAtom().getAtom() : null;
      return atom != null && "module".equals(atom.getName());
    }
  }

  public static class ErlangFunctionCallFunctionArgument extends ErlangFunctionCallQAtomArgument {
    public ErlangFunctionCallFunctionArgument() {
      super("functionCallFunctionArgument");
    }

    @Override
    public boolean acceptsAtomArgument(@NotNull ErlangFunctionCallExpression call, int position) {
      int moduleArgPosition = position - 1;
      List<ErlangExpression> expressions = call.getArgumentList().getExpressionList();
      ErlangExpression moduleArg = position < 1 ? null : expressions.get(moduleArgPosition);
      ErlangMaxExpression moduleExpr = ObjectUtils.tryCast(moduleArg, ErlangMaxExpression.class);
      ErlangQAtom moduleAtom = moduleExpr != null ? moduleExpr.getQAtom() : null;
      return moduleAtom != null && ErlangFunctionCallModuleArgument.isModuleParameter(call, moduleArgPosition);
    }
  }
}
