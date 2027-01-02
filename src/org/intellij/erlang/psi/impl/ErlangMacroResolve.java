package org.intellij.erlang.psi.impl;

import com.intellij.openapi.progress.ProgressManager;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.roots.ProjectRootManager;
import com.intellij.openapi.util.text.StringUtil;
import com.intellij.psi.PsiComment;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiPolyVariantReference;
import com.intellij.psi.PsiReference;
import com.intellij.psi.PsiWhiteSpace;
import com.intellij.psi.ResolveResult;
import com.intellij.psi.util.CachedValueProvider;
import com.intellij.psi.util.CachedValuesManager;
import com.intellij.psi.util.PsiModificationTracker;
import com.intellij.psi.util.PsiTreeUtil;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.ErlangTypes;
import org.intellij.erlang.parser.macro.ErlangMacroArgSplitter;
import org.intellij.erlang.parser.macro.ErlangMacroExpander;
import org.intellij.erlang.psi.ErlangArgumentDefinition;
import org.intellij.erlang.psi.ErlangArgumentDefinitionList;
import org.intellij.erlang.psi.ErlangAtomAttribute;
import org.intellij.erlang.psi.ErlangAttribute;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.ErlangInclude;
import org.intellij.erlang.psi.ErlangIncludeLib;
import org.intellij.erlang.psi.ErlangMacros;
import org.intellij.erlang.psi.ErlangMacrosDefinition;
import org.intellij.erlang.psi.ErlangMacrosName;
import org.intellij.erlang.psi.ErlangMaxExpression;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.*;
import java.util.function.Predicate;

/**
 * The {@code -define} a macro use names, chosen by arity as {@code epp} does: the definition with as many
 * parameters as the use has arguments, else the one without a parameter list when no other arity is in scope (epp then
 * leaves the parentheses as a call), else the first one found. Definitions of the file come before those of its headers.
 */
public final class ErlangMacroResolve {
  /** The use has no argument list. */
  public static final int NO_ARGUMENTS = -1;
  /** The argument list is not closed. */
  public static final int UNKNOWN = -2;

  private ErlangMacroResolve() {
  }

  public static @Nullable ErlangMacrosDefinition resolve(@NotNull ErlangFile file, @NotNull String name, int arity) {
    return resolve(file, name, arity, null);
  }

  /** The first of {@link #resolveAll} at the use, else the first definition the file sees. */
  public static @Nullable ErlangMacrosDefinition resolve(@NotNull ErlangFile file, @NotNull String name, int arity, @Nullable PsiElement use) {
    List<ErlangMacrosDefinition> all = resolveAll(file, name, arity, use);
    if (!all.isEmpty()) return all.get(0);
    List<ErlangMacrosDefinition> candidates = candidatesAt(file, name, use);
    return candidates.isEmpty() ? null : candidates.get(0);
  }

  /**
   * The definitions that epp may choose for a use with this many arguments, in every
   * conditional branch: those with the same number of parameters, else those without a parameter list when no other
   * arity is in scope (epp then leaves the parentheses as a call); with an unclosed argument list, every definition.
   * Empty when none fits (epp: argument mismatch). A use refers to each of them; a use of another arity refers to none
   * of them.
   */
  public static @NotNull List<ErlangMacrosDefinition> matching(@NotNull ErlangFile file, @NotNull String name, int arity) {
    return matching(file, name, arity, null);
  }

  /** {@link #matching} among the definitions in force at the use ({@link #candidatesAt}). */
  public static @NotNull List<ErlangMacrosDefinition> matching(@NotNull ErlangFile file, @NotNull String name, int arity, @Nullable PsiElement use) {
    return selectByArity(candidatesAt(file, name, use), arity);
  }

  private static @NotNull List<ErlangMacrosDefinition> selectByArity(@NotNull List<ErlangMacrosDefinition> candidates, int arity) {
    if (candidates.isEmpty() || arity == UNKNOWN) return candidates;
    List<ErlangMacrosDefinition> same = new ArrayList<>();
    List<ErlangMacrosDefinition> none = new ArrayList<>();
    boolean otherArity = false;
    for (ErlangMacrosDefinition d : candidates) {
      int a = arity(d);
      if (a == arity) same.add(d);
      else if (a == NO_ARGUMENTS) none.add(d);
      else if (branchState(d) == ACTIVE) otherArity = true;
    }
    if (!same.isEmpty()) return same;
    return otherArity ? List.of() : none;
  }

  /**
   * The definitions a use resolves to: of {@link #matching}, the one in the active branch when
   * the file tells it (see {@link #branchState}), else all of them except those in a branch known to be inactive (go to
   * declaration then offers them all).
   */
  public static @NotNull List<ErlangMacrosDefinition> resolveAll(@NotNull ErlangFile file, @NotNull String name, int arity) {
    return resolveAll(file, name, arity, null);
  }

  /** {@link #resolveAll} among the definitions in force at the use ({@link #candidatesAt}). */
  public static @NotNull List<ErlangMacrosDefinition> resolveAll(@NotNull ErlangFile file, @NotNull String name, int arity, @Nullable PsiElement use) {
    List<ErlangMacrosDefinition> m = matching(file, name, arity, use);
    if (m.size() <= 1) return m;
    List<ErlangMacrosDefinition> active = new ArrayList<>(), possible = new ArrayList<>();
    for (ErlangMacrosDefinition d : m) {
      int state = branchState(d);
      if (state == ACTIVE) active.add(d);
      if (state != INACTIVE) possible.add(d);
    }
    if (active.size() == 1) return active;
    return possible.isEmpty() ? m : possible;
  }

  public static final int ACTIVE = 1, INACTIVE = 2, UNKNOWN_BRANCH = 3;

  /**
   * Whether the branch of a definition is active, as far as its own file tells: every
   * enclosing {@code -ifdef(X)}/{@code -ifndef(X)} (and its {@code -else}) is decided when X is predefined or defined
   * earlier in the file outside any branch; a macro that the file does not define may come from a build flag
   * ({@code -DTEST}), so its branch stays unknown, as does every {@code -if}/{@code -elif} and every header definition.
   * A definition outside any branch is active.
   */
  public static int branchState(@NotNull ErlangMacrosDefinition d) {
    PsiFile file = d.getContainingFile();
    if (!(file instanceof ErlangFile ef) || d.getParent() != file) return UNKNOWN_BRANCH;
    Integer s = CachedValuesManager.getCachedValue(ef, () -> CachedValueProvider.Result.create(
      computeBranchStates(ef), ef)).get(d);
    return s == null ? UNKNOWN_BRANCH : s;
  }

  private record Condition(@Nullable String macro, boolean ifdef, boolean decidable, boolean inElse) {
    Condition toElse() {
      return new Condition(macro, ifdef, decidable, true);
    }
  }

  private static @NotNull Map<ErlangMacrosDefinition, Integer> computeBranchStates(@NotNull ErlangFile file) {
    Map<ErlangMacrosDefinition, Integer> r = new HashMap<>();
    Set<String> defined = new HashSet<>();
    Deque<Condition> stack = new ArrayDeque<>();
    for (PsiElement c = file.getFirstChild(); c != null; c = c.getNextSibling()) {
      if (c instanceof ErlangMacrosDefinition d) {
        int state = ACTIVE;
        for (Condition k : stack) {
          if (!k.decidable() || k.macro() == null) {
            state = state == INACTIVE ? INACTIVE : UNKNOWN_BRANCH;
            continue;
          }
          boolean isDefined = defined.contains(k.macro()) || ErlangMacroExpander.PREDEFINED.contains(k.macro());
          if (!isDefined) {
            state = state == INACTIVE ? INACTIVE : UNKNOWN_BRANCH;
            continue;
          }
          boolean branchActive = k.ifdef() != k.inElse();
          if (!branchActive) state = INACTIVE;
        }
        r.put(d, state);
        if (stack.isEmpty() && d.getName() != null) defined.add(d.getName());
        continue;
      }
      if (!(c instanceof ErlangAttribute attribute)) continue;
      if (attribute.getElseAtomAttribute() != null) {
        Condition top = stack.poll();
        if (top != null) stack.push(top.toElse());
        continue;
      }
      if (attribute.getIfAtomAttribute() != null) {
        stack.push(new Condition(null, true, false, false));
        continue;
      }
      ErlangAtomAttribute atom = attribute.getAtomAttribute();
      if (atom == null) continue;
      ErlangMacrosName m = PsiTreeUtil.getChildOfType(atom, ErlangMacrosName.class);
      String macro = m == null ? null : StringUtil.unquoteString(m.getText(), '\'');
      switch (atom.getName()) {
        case "ifdef" -> stack.push(new Condition(macro, true, true, false));
        case "ifndef" -> stack.push(new Condition(macro, false, true, false));
        case "elif" -> {
          stack.poll();
          stack.push(new Condition(null, true, false, false));
        }
        case "endif" -> stack.poll();
        case "undef" -> {
          if (macro != null) defined.remove(macro);
        }
        default -> {
        }
      }
    }
    return r;
  }

  /**
   * Of the functions that the headers of a module define, in include order, the first one in a branch that epp takes
   * when it compiles the module: the module and its headers are walked as epp reads them, following each
   * {@code -include}, {@code -define} and {@code -undef} outside a skipped branch. A macro that nothing defines is taken
   * as undefined, as erlc without {@code -D} options does. A branch of {@code -if}/{@code -elif}, or one that tests a
   * predefined macro or a macro defined in a branch that may be skipped, is unknown: its functions come after those of
   * taken branches and before those of skipped ones.
   */
  public static @Nullable ErlangFunction preferActiveBranch(@NotNull ErlangFile module, @NotNull List<ErlangFunction> functions) {
    if (functions.size() <= 1) return functions.isEmpty() ? null : functions.get(0);
    Map<PsiElement, Integer> states = functionBranchStates(module);
    ErlangFunction best = null;
    int bestRank = Integer.MAX_VALUE;
    for (ErlangFunction f : functions) {
      int rank = rank(states.getOrDefault(f, UNKNOWN_BRANCH));
      if (rank < bestRank) {
        best = f;
        bestRank = rank;
      }
    }
    return best;
  }

  /**
   * Whether epp surely reads a function or an {@code -import} attribute of a header of the module when it compiles the
   * module, as {@link #preferActiveBranch} decides it: it is in a taken branch of a header included from a taken branch.
   * A branch that is skipped or that cannot be decided gives false.
   */
  public static boolean isTakenInHeader(@NotNull ErlangFile module, @NotNull PsiElement functionOrImport) {
    return functionBranchStates(module).getOrDefault(functionOrImport, INACTIVE) == ACTIVE;
  }

  private static @NotNull Map<PsiElement, Integer> functionBranchStates(@NotNull ErlangFile module) {
    return CachedValuesManager.getCachedValue(module, () -> CachedValueProvider.Result.create(
      new FunctionBranches().walk(module).states, PsiModificationTracker.MODIFICATION_COUNT,
      ProjectRootManager.getInstance(module.getProject())));
  }

  private static int rank(int state) {
    return state == ACTIVE ? 0 : state == UNKNOWN_BRANCH ? 1 : 2;
  }

  /** The branch states of the functions and {@code -import} attributes of a module and its headers, for {@link #preferActiveBranch}. */
  private static final class FunctionBranches {
    private static final class Frame {
      int state;
      boolean anyActive, anyUnknown;

      Frame(int state) {
        this.state = state;
        anyActive = state == ACTIVE;
        anyUnknown = state == UNKNOWN_BRANCH;
      }
    }

    final Map<PsiElement, Integer> states = new HashMap<>();
    private final Set<String> defined = new HashSet<>(), maybeDefined = new HashSet<>();
    private final Deque<Frame> stack = new ArrayDeque<>();
    private final Set<ErlangFile> open = new HashSet<>();

    private int current() {
      int state = ACTIVE;
      for (Frame f : stack) {
        if (f.state == INACTIVE) return INACTIVE;
        if (f.state == UNKNOWN_BRANCH) state = UNKNOWN_BRANCH;
      }
      return state;
    }

    private int test(@Nullable String macro, boolean ifdef) {
      if (macro == null || maybeDefined.contains(macro) || ErlangMacroExpander.PREDEFINED.contains(macro)) return UNKNOWN_BRANCH;
      return defined.contains(macro) == ifdef ? ACTIVE : INACTIVE;
    }

    @NotNull FunctionBranches walk(@NotNull ErlangFile file) {
      if (!open.add(file)) return this;
      for (PsiElement c = file.getFirstChild(); c != null; c = c.getNextSibling()) {
        ProgressManager.checkCanceled();
        int state = current();
        if (c instanceof ErlangFunction f) {
          states.merge(f, state, (a, b) -> rank(a) <= rank(b) ? a : b);
          continue;
        }
        if (c instanceof ErlangMacrosDefinition d) {
          String name = d.getName();
          if (name == null || state == INACTIVE) continue;
          if (state == ACTIVE) {
            defined.add(name);
            maybeDefined.remove(name);
          }
          else if (!defined.contains(name)) {
            maybeDefined.add(name);
          }
          continue;
        }
        ErlangInclude include = c instanceof ErlangInclude i ? i : PsiTreeUtil.getChildOfType(c, ErlangInclude.class);
        ErlangIncludeLib includeLib = c instanceof ErlangIncludeLib i ? i : PsiTreeUtil.getChildOfType(c, ErlangIncludeLib.class);
        if (include != null || includeLib != null) {
          if (state == INACTIVE) continue;
          List<ErlangFile> headers = include != null ? ErlangPsiImplUtil.getDirectlyIncludedFiles(include, file)
                                                     : ErlangPsiImplUtil.getDirectlyIncludedFiles(includeLib, file);
          for (ErlangFile h : headers) walk(h);
          continue;
        }
        if (!(c instanceof ErlangAttribute attribute)) continue;
        if (attribute.getImportDirective() != null) {
          states.merge(attribute, state, (a, b) -> rank(a) <= rank(b) ? a : b);
          continue;
        }
        if (attribute.getElseAtomAttribute() != null) {
          Frame top = stack.peek();
          if (top != null) top.state = top.anyActive ? INACTIVE : top.anyUnknown ? UNKNOWN_BRANCH : ACTIVE;
          continue;
        }
        if (attribute.getIfAtomAttribute() != null) {
          stack.push(new Frame(UNKNOWN_BRANCH));
          continue;
        }
        ErlangAtomAttribute atom = attribute.getAtomAttribute();
        if (atom == null) continue;
        ErlangMacrosName m = PsiTreeUtil.getChildOfType(atom, ErlangMacrosName.class);
        String macro = m == null ? null : StringUtil.unquoteString(m.getText(), '\'');
        switch (atom.getName()) {
          case "ifdef" -> stack.push(new Frame(test(macro, true)));
          case "ifndef" -> stack.push(new Frame(test(macro, false)));
          case "elif" -> {
            Frame top = stack.peek();
            if (top != null) {
              top.state = top.anyActive ? INACTIVE : UNKNOWN_BRANCH;
              top.anyUnknown |= top.state == UNKNOWN_BRANCH;
            }
          }
          case "endif" -> stack.poll();
          case "undef" -> {
            if (macro == null || state == INACTIVE) continue;
            if (state == ACTIVE) maybeDefined.remove(macro);
            else if (defined.contains(macro)) maybeDefined.add(macro);
            defined.remove(macro);
          }
          default -> {
          }
        }
      }
      open.remove(file);
      return this;
    }
  }

  /** The attribute when the name is the one of {@code -ifdef(X)}, {@code -ifndef(X)} or {@code -undef(X)}, else null. */
  public static @Nullable ErlangAttribute directiveOf(@NotNull ErlangMacrosName name) {
    if (!(name.getParent() instanceof ErlangAtomAttribute atom) || !(atom.getParent() instanceof ErlangAttribute attribute)) return null;
    String n = atom.getName();
    return "ifdef".equals(n) || "ifndef".equals(n) || "undef".equals(n) ? attribute : null;
  }

  /**
   * Epp tests the name of a directive against what is defined at that point, any arity: the definitions before the
   * directive in the file, and those of the headers included before it. None: no target (not a definition after it).
   */
  public static @NotNull List<ErlangMacrosDefinition> definedBefore(@NotNull ErlangFile file, @NotNull PsiElement directive, @NotNull String name) {
    int at = directive.getTextRange().getStartOffset();
    List<ErlangMacrosDefinition> r = new ArrayList<>();
    for (ErlangMacrosDefinition d : file.getMacroses()) {
      if (name.equals(d.getName()) && d.getTextRange().getStartOffset() < at) r.add(d);
    }
    List<List<ErlangFile>> included = new ArrayList<>();
    for (ErlangInclude inc : file.getIncludes()) {
      if (inc.getTextRange().getStartOffset() < at) included.add(ErlangPsiImplUtil.getDirectlyIncludedFiles(inc, file));
    }
    for (ErlangIncludeLib inc : file.getIncludeLibs()) {
      if (inc.getTextRange().getStartOffset() < at) included.add(ErlangPsiImplUtil.getDirectlyIncludedFiles(inc, file));
    }
    for (List<ErlangFile> headers : included) {
      for (ErlangFile h : headers) {
        for (ErlangMacrosDefinition d : h.getMacroses()) if (name.equals(d.getName()) && !r.contains(d)) r.add(d);
        for (ErlangMacrosDefinition d : ErlangPsiImplUtil.getErlangMacrosFromIncludes(h, true, "")) {
          if (name.equals(d.getName()) && !r.contains(d)) r.add(d);
        }
      }
    }
    return r;
  }

  /**
   * The targets of the name of a directive: what is defined before it ({@link #definedBefore}); when nothing is, the
   * definitions of the name in the conditional body that the directive opens (a header guard
   * {@code -ifndef(X). -define(X, 1). -endif.}), so that navigation and rename work from the guard's name.
   */
  public static @NotNull List<ErlangMacrosDefinition> directiveTargets(@NotNull ErlangFile file, @NotNull ErlangAttribute directive,
                                                                     @NotNull String name) {
    List<ErlangMacrosDefinition> before = definedBefore(file, directive, name);
    if (!before.isEmpty() || directive.getParent() != file) return before;
    List<ErlangMacrosDefinition> inBody = new ArrayList<>();
    int depth = 0;
    for (PsiElement c = directive.getNextSibling(); c != null; c = c.getNextSibling()) {
      if (c instanceof ErlangMacrosDefinition d) {
        if (name.equals(d.getName())) inBody.add(d);
        continue;
      }
      if (!(c instanceof ErlangAttribute attribute)) continue;
      if (attribute.getIfAtomAttribute() != null) {
        depth++;
        continue;
      }
      ErlangAtomAttribute atom = attribute.getAtomAttribute();
      if (atom == null) continue;
      String a = atom.getName();
      if ("ifdef".equals(a) || "ifndef".equals(a)) depth++;
      else if ("endif".equals(a) && depth-- == 0) break;
    }
    return inBody;
  }

  /** The definitions of the name that the file sees: its own, then those of the headers it includes. */
  public static @NotNull List<ErlangMacrosDefinition> candidates(@NotNull ErlangFile file, @NotNull String name) {
    List<ErlangMacrosDefinition> r = new ArrayList<>();
    for (ErlangMacrosDefinition d : visible(file).all) if (name.equals(d.getName())) r.add(d);
    return r;
  }

  /**
   * The definitions of the name in force at a use, as epp sees them: walking the file's top-level forms up to the use, a
   * {@code -define} outside any conditional replaces the earlier definition of its arity, one inside a conditional is
   * an alternative (the branch may or may not be taken), an {@code -undef} outside any conditional ends every arity of
   * the name, and an {@code -include} brings the header's definitions at that point. Without a use, for a use inside a
   * {@code -define} body (expanded where the macro is used, so later definitions count), or when nothing is in force
   * there (epp would say "undefined macro"; the plugin stays as lenient as before): {@link #candidates}.
   */
  public static @NotNull List<ErlangMacrosDefinition> candidatesAt(@NotNull ErlangFile file, @NotNull String name, @Nullable PsiElement use) {
    if (use == null || use.getContainingFile() != file || PsiTreeUtil.getParentOfType(use, ErlangMacrosDefinition.class) != null) {
      return candidates(file, name);
    }
    List<ErlangMacrosDefinition> r = inForceAt(file, name, use);
    return r.isEmpty() ? candidates(file, name) : r;
  }

  /** The definitions of the name in force at a use of the file outside -define bodies, as {@link #candidatesAt}, without its fallback. */
  private static @NotNull List<ErlangMacrosDefinition> inForceAt(@NotNull ErlangFile file, @NotNull String name, @NotNull PsiElement use) {
    int at = use.getTextRange().getStartOffset();
    Map<Integer, List<ErlangMacrosDefinition>> byArity = new LinkedHashMap<>();
    for (Event e : visible(file).events) {
      if (e.offset >= at) break;
      if (e.definition != null) {
        if (!name.equals(e.definition.getName())) continue;
        List<ErlangMacrosDefinition> list = byArity.computeIfAbsent(arity(e.definition), k -> new ArrayList<>());
        if (e.depth == 0 && !e.fromHeader) list.clear();
        if (!list.contains(e.definition)) list.add(e.definition);
      }
      else if (name.equals(e.undef) && e.depth == 0) {
        byArity.clear();
      }
    }
    List<ErlangMacrosDefinition> r = new ArrayList<>();
    for (List<ErlangMacrosDefinition> list : byArity.values()) r.addAll(list);
    return r;
  }

  /** One top-level step of the file (or an included header) for {@link #candidatesAt}: a definition or an undef. */
  private record Event(int offset, int depth, @Nullable ErlangMacrosDefinition definition, @Nullable String undef, boolean fromHeader) {
  }

  private record Visible(@NotNull List<ErlangMacrosDefinition> all, @NotNull List<Event> events) {
  }

  /** The definitions the file sees and the steps of its top level; cached until a PSI change (headers count too). */
  private static @NotNull Visible visible(@NotNull ErlangFile file) {
    return CachedValuesManager.getCachedValue(file, () -> CachedValueProvider.Result.create(
      computeVisible(file), PsiModificationTracker.MODIFICATION_COUNT, ProjectRootManager.getInstance(file.getProject())));
  }

  private static @NotNull Visible computeVisible(@NotNull ErlangFile file) {
    List<ErlangMacrosDefinition> all = new ArrayList<>(file.getMacroses());
    all.addAll(ErlangPsiImplUtil.getErlangMacrosFromIncludes(file, true, ""));
    List<Event> events = new ArrayList<>();
    int depth = 0;
    for (PsiElement c = file.getFirstChild(); c != null; c = c.getNextSibling()) {
      int offset = c.getTextRange().getStartOffset();
      if (c instanceof ErlangMacrosDefinition d) {
        if (d.getName() != null) events.add(new Event(offset, depth, d, null, false));
        continue;
      }
      ErlangInclude include = c instanceof ErlangInclude i ? i : PsiTreeUtil.getChildOfType(c, ErlangInclude.class);
      ErlangIncludeLib includeLib = c instanceof ErlangIncludeLib i ? i : PsiTreeUtil.getChildOfType(c, ErlangIncludeLib.class);
      if (include != null || includeLib != null) {
        List<ErlangFile> headers = include != null ? ErlangPsiImplUtil.getDirectlyIncludedFiles(include, file)
                                                   : ErlangPsiImplUtil.getDirectlyIncludedFiles(includeLib, file);
        Set<ErlangFile> seen = new HashSet<>();
        seen.add(file);
        for (ErlangFile h : headers) collectHeaderEvents(h, offset, depth, events, seen);
        continue;
      }
      if (!(c instanceof ErlangAttribute attribute)) continue;
      if (attribute.getIfAtomAttribute() != null) {
        depth++;
        continue;
      }
      ErlangAtomAttribute atom = attribute.getAtomAttribute();
      if (atom == null) continue;
      switch (atom.getName()) {
        case "ifdef", "ifndef" -> depth++;
        case "endif" -> depth = Math.max(0, depth - 1);
        case "undef" -> {
          ErlangMacrosName m = PsiTreeUtil.getChildOfType(atom, ErlangMacrosName.class);
          if (m != null) events.add(new Event(offset, depth, null, StringUtil.unquoteString(m.getText(), '\''), false));
        }
        default -> {
        }
      }
    }
    return new Visible(List.copyOf(all), List.copyOf(events));
  }

  private static void collectHeaderEvents(@NotNull ErlangFile header, int offset, int baseDepth,
                                          @NotNull List<Event> events, @NotNull Set<ErlangFile> seen) {
    if (!seen.add(header)) return;
    int depth = baseDepth;
    for (PsiElement c = header.getFirstChild(); c != null; c = c.getNextSibling()) {
      ProgressManager.checkCanceled();
      if (c instanceof ErlangMacrosDefinition d) {
        if (d.getName() != null) events.add(new Event(offset, depth, d, null, true));
        continue;
      }
      ErlangInclude include = c instanceof ErlangInclude i ? i : PsiTreeUtil.getChildOfType(c, ErlangInclude.class);
      ErlangIncludeLib includeLib = c instanceof ErlangIncludeLib i ? i : PsiTreeUtil.getChildOfType(c, ErlangIncludeLib.class);
      if (include != null || includeLib != null) {
        List<ErlangFile> headers = include != null ? ErlangPsiImplUtil.getDirectlyIncludedFiles(include, header)
                                                   : ErlangPsiImplUtil.getDirectlyIncludedFiles(includeLib, header);
        for (ErlangFile h : headers) collectHeaderEvents(h, offset, depth, events, seen);
        continue;
      }
      if (!(c instanceof ErlangAttribute attribute)) continue;
      ErlangAtomAttribute atom = attribute.getAtomAttribute();
      String a = attribute.getIfAtomAttribute() != null ? "if" : atom != null ? atom.getName() : null;
      if ("if".equals(a) || "ifdef".equals(a) || "ifndef".equals(a)) depth++;
      else if ("endif".equals(a)) depth = Math.max(baseDepth, depth - 1);
      else if ("undef".equals(a)) {
        ErlangMacrosName m = PsiTreeUtil.getChildOfType(atom, ErlangMacrosName.class);
        if (m != null) events.add(new Event(offset, depth, null, StringUtil.unquoteString(m.getText(), '\''), true));
      }
    }
    seen.remove(header);
  }

  /**
   * The target of a macro reference for code that needs one definition (parameter info, record
   * fields of a macro body, the inspections): its single target, else the first of its possible definitions.
   */
  public static @Nullable PsiElement firstTarget(@Nullable PsiReference ref) {
    if (ref == null) return null;
    PsiElement single = ref.resolve();
    if (single != null) return single;
    if (ref instanceof PsiPolyVariantReference p) {
      for (ResolveResult r : p.multiResolve(false)) if (r.getElement() != null) return r.getElement();
    }
    return null;
  }

  /** The file sees the definition, or sees no definition of its name at all. */
  public static boolean isVisibleOrUnknown(@NotNull ErlangFile file, @NotNull ErlangMacrosDefinition d) {
    String name = d.getName();
    if (name == null) return false;
    List<ErlangMacrosDefinition> c = candidates(file, name);
    return c.isEmpty() || c.contains(d);
  }

  /**
   * Epp's errors of a {@code -define}: "redefining macro" where it is certain ({@link #isRedefinition}), "badly formed
   * 'define'" for a parameter that is not a variable, "argument 'X' already used"; by element, in order.
   */
  public static @NotNull Map<PsiElement, String> defineProblems(@NotNull ErlangMacrosDefinition d) {
    Map<PsiElement, String> r = new LinkedHashMap<>();
    ErlangMacrosName name = d.getMacrosName();
    if (name != null && isRedefinition(d)) r.put(name, "Redefining macro '" + d.getName() + "'");
    ErlangArgumentDefinitionList list = d.getArgumentDefinitionList();
    if (list == null) return r;
    Set<String> seen = new HashSet<>();
    for (ErlangArgumentDefinition a : list.getArgumentDefinitionList()) {
      String text = a.getText();
      if (!(a.getExpression() instanceof ErlangMaxExpression m) || m.getQVar() == null || !m.getQVar().getText().equals(text)) {
        r.put(a, "Badly formed 'define': a parameter must be a variable");
      }
      else if (!seen.add(text)) {
        r.put(a, "Argument '" + text + "' already used");
      }
    }
    return r;
  }

  /**
   * Epp's "argument mismatch for macro" at a use, or null: no definition takes as many arguments as the use has, and
   * either none takes no parameter list or another definition with a parameter list is unconditionally in force at the
   * use (epp uses a parameterless definition for a call with arguments only when it is the sole definition). Only where
   * it is certain: every include of the file resolves (no definition is out of sight), the use is in no conditional
   * branch (it may be skipped), and no conditional tests the name (a build flag may give it).
   */
  public static @Nullable String argumentMismatch(@NotNull PsiElement nameLeaf, @NotNull String name) {
    if (!(nameLeaf.getContainingFile() instanceof ErlangFile file) || !allIncludesResolve(file)) return null;
    int arity = arityAfter(nameLeaf);
    if (arity == UNKNOWN) return null;
    // epp's predefined ?FEATURE_ENABLED(F) and ?FEATURE_AVAILABLE(F) stay next to own definitions of other arities,
    // until an -undef of the name
    if (arity == 1 && ("FEATURE_ENABLED".equals(name) || "FEATURE_AVAILABLE".equals(name)) &&
        undefBefore(file, name, nameLeaf) != UNDEF_SURE) {
      return null;
    }
    List<ErlangMacrosDefinition> candidates = candidates(file, name);
    if (candidates.isEmpty()) return null;
    boolean hasNone = false;
    for (ErlangMacrosDefinition d : candidates) {
      int a = arity(d);
      if (a == arity) return null;
      if (a == NO_ARGUMENTS) hasNone = true;
    }
    if (isInConditional(nameLeaf) || isTestedByConditional(file, name)) return null;
    if (hasNone && !hasUnconditionalOtherArityAt(file, name, nameLeaf)) return null;
    String uses = arity == NO_ARGUMENTS ? "no arguments" : arity == 1 ? "1 argument" : arity + " arguments";
    return "Argument mismatch for macro '?" + name + "': no definition takes " + uses;
  }

  /**
   * At least one definition of {@code name} with a parameter list is unconditionally in force at {@code use} (outside
   * {@code -define} bodies): defined before the use outside every conditional, with no {@code -undef} of {@code name}
   * (conditional or not, in the file or an included header) after it before the use.
   */
  private static boolean hasUnconditionalOtherArityAt(@NotNull ErlangFile file, @NotNull String name, @NotNull PsiElement use) {
    if (PsiTreeUtil.getParentOfType(use, ErlangMacrosDefinition.class) != null) return false;
    return surelyDefinesOtherArity(file, name, use.getTextRange().getStartOffset(), new HashSet<>());
  }

  /**
   * The file (up to {@code beforeOffset}), or a header it includes, unconditionally defines {@code name} with a
   * parameter list (outside every conditional of the include chain) with no {@code -undef} of {@code name} after it.
   */
  private static boolean surelyDefinesOtherArity(@NotNull ErlangFile file, @NotNull String name, int beforeOffset,
                                                 @NotNull Set<ErlangFile> seen) {
    if (!seen.add(file)) return false;
    boolean sure = false;
    int depth = 0;
    for (PsiElement c = file.getFirstChild(); c != null && c.getTextRange().getStartOffset() < beforeOffset; c = c.getNextSibling()) {
      ProgressManager.checkCanceled();
      if (c instanceof ErlangMacrosDefinition d) {
        if (depth == 0 && name.equals(d.getName()) && arity(d) != NO_ARGUMENTS) sure = true;
        continue;
      }
      ErlangInclude include = c instanceof ErlangInclude i ? i : PsiTreeUtil.getChildOfType(c, ErlangInclude.class);
      ErlangIncludeLib includeLib = c instanceof ErlangIncludeLib i ? i : PsiTreeUtil.getChildOfType(c, ErlangIncludeLib.class);
      if (include != null || includeLib != null) {
        List<ErlangFile> headers = include != null ? ErlangPsiImplUtil.getDirectlyIncludedFiles(include, file)
                                                   : ErlangPsiImplUtil.getDirectlyIncludedFiles(includeLib, file);
        for (ErlangFile h : headers) {
          Set<ErlangFile> undefSeen = new HashSet<>();
          undefSeen.add(file);
          if (undefines(h, name, undefSeen)) sure = false;
          if (depth == 0 && surelyDefinesOtherArity(h, name, Integer.MAX_VALUE, seen)) sure = true;
        }
        continue;
      }
      if (!(c instanceof ErlangAttribute attribute)) continue;
      ErlangAtomAttribute atom = attribute.getAtomAttribute();
      String a = attribute.getIfAtomAttribute() != null ? "if" : atom != null ? atom.getName() : null;
      if ("if".equals(a) || "ifdef".equals(a) || "ifndef".equals(a)) depth++;
      else if ("endif".equals(a)) depth = Math.max(0, depth - 1);
      else if ("undef".equals(a) && isUndefOf(atom, name)) sure = false;
    }
    seen.remove(file);
    return sure;
  }

  /**
   * Epp's "argument mismatch for macro" at a use of a predefined feature macro ({@code FEATURE_ENABLED},
   * {@code FEATURE_AVAILABLE}) that the file defines too. Epp keeps the predefined definition, which takes one argument,
   * next to the file's own ones, so a definition without a parameter list matches only a use without arguments, and
   * only the definitions in force at the use count. For a use outside -define bodies (epp checks a body where the macro
   * is expanded; the caller skips those), and only where it is certain, as {@link #argumentMismatch}; an {@code -undef} of the name before the use,
   * in the file or in a header it includes, may remove the predefined definition, so then nothing is certain. Without one, the
   * predefined definition decides every {@code -ifdef}/{@code -ifndef} of the name before the use, and the file's definitions in the
   * branches it skips do not count. In a header the
   * modules that include it are unknown, so only a use that is a mismatch with and without the predefined definition.
   */
  public static boolean isFeatureArgumentMismatch(@NotNull PsiElement nameLeaf, @NotNull String name) {
    if (!(nameLeaf.getContainingFile() instanceof ErlangFile file) || !allIncludesResolve(file)) return false;
    int arity = arityAfter(nameLeaf);
    if (arity == UNKNOWN || arity == 1) return false;
    if (file.getFileType() == ErlangFileType.HEADER) return argumentMismatch(nameLeaf, name) != null;
    if (undefBefore(file, name, nameLeaf) != UNDEF_NONE) return false;
    // without an -undef the predefined definition is always there, so every -ifdef/-ifndef of the name is decided
    Set<ErlangMacrosDefinition> skipped = skippedWhileDefined(file, name);
    for (ErlangMacrosDefinition d : inForceAt(file, name, nameLeaf)) if (arity(d) == arity && !skipped.contains(d)) return false;
    return !isInConditional(nameLeaf);
  }

  private static final int BRANCH_UNRELATED = 0, BRANCH_SKIPPED = 1, BRANCH_TAKEN = 2, BRANCH_AFTER_TAKEN = 3;

  /**
   * The definitions of the file in a branch that epp skips while the name is defined: before the {@code -else} of an
   * {@code -ifndef} of the name, after the {@code -else} (or an {@code -elif}) of an {@code -ifdef} of it, and in the
   * branches nested in those. A branch after an {@code -elif} of an {@code -ifndef} of the name is unknown.
   */
  private static @NotNull Set<ErlangMacrosDefinition> skippedWhileDefined(@NotNull ErlangFile file, @NotNull String name) {
    Set<ErlangMacrosDefinition> r = new HashSet<>();
    Deque<Integer> stack = new ArrayDeque<>();
    for (PsiElement c = file.getFirstChild(); c != null; c = c.getNextSibling()) {
      ProgressManager.checkCanceled();
      if (c instanceof ErlangMacrosDefinition d) {
        if (stack.contains(BRANCH_SKIPPED) || stack.contains(BRANCH_AFTER_TAKEN)) r.add(d);
        continue;
      }
      if (!(c instanceof ErlangAttribute attribute)) continue;
      if (attribute.getElseAtomAttribute() != null) {
        Integer top = stack.poll();
        if (top != null) {
          stack.push(top == BRANCH_SKIPPED ? BRANCH_TAKEN : top == BRANCH_UNRELATED ? BRANCH_UNRELATED : BRANCH_AFTER_TAKEN);
        }
        continue;
      }
      if (attribute.getIfAtomAttribute() != null) {
        stack.push(BRANCH_UNRELATED);
        continue;
      }
      ErlangAtomAttribute atom = attribute.getAtomAttribute();
      if (atom == null) continue;
      ErlangMacrosName m = PsiTreeUtil.getChildOfType(atom, ErlangMacrosName.class);
      boolean tests = m != null && name.equals(StringUtil.unquoteString(m.getText(), '\''));
      switch (atom.getName()) {
        case "ifdef" -> stack.push(tests ? BRANCH_TAKEN : BRANCH_UNRELATED);
        case "ifndef" -> stack.push(tests ? BRANCH_SKIPPED : BRANCH_UNRELATED);
        case "elif" -> {
          Integer top = stack.poll();
          if (top != null) stack.push(top == BRANCH_TAKEN || top == BRANCH_AFTER_TAKEN ? BRANCH_AFTER_TAKEN : BRANCH_UNRELATED);
        }
        case "endif" -> stack.poll();
        default -> {
        }
      }
    }
    return r;
  }

  /**
   * Epp's "undefined macro" at a use of a predefined macro that no -define resolves: an {@code -undef} of the
   * name comes before it outside every conditional, both of the module and, for an {@code -undef} in a header, of every
   * file along the include chain ({@link #undefBefore}). In a -define body, which epp checks where the macro is expanded,
   * only when a later use outside -define bodies and conditionals, itself after such an {@code -undef}, expands that very
   * definition ({@link #isExpandedAfter}). Only where it is certain, as {@link #argumentMismatch}; in a header the modules that include it are unknown.
   */
  public static boolean isFeatureMacroUndefined(@NotNull PsiElement nameLeaf, @NotNull String name) {
    if (!(nameLeaf.getContainingFile() instanceof ErlangFile file) || file.getFileType() == ErlangFileType.HEADER) return false;
    if (!allIncludesResolve(file) || undefBefore(file, name, nameLeaf) != UNDEF_SURE) return false;
    if (isInConditional(nameLeaf) || isTestedByConditional(file, name)) return false;
    ErlangMacrosDefinition body = PsiTreeUtil.getParentOfType(nameLeaf, ErlangMacrosDefinition.class);
    return body == null || isExpandedAfter(body, use -> undefBefore(file, name, use) == UNDEF_SURE);
  }

  /**
   * A use outside every -define body and conditional, after the definition and before any {@code -undef} of its name,
   * expands the definition: directly, its argument count selecting it among the definitions in force there, or through
   * the bodies of other definitions, each selected in the same way at that use. Only uses that the condition accepts
   * count. A use in the arguments of another macro use does not count: epp expands it only where the body of that macro
   * uses the parameter.
   */
  private static boolean isExpandedAfter(@NotNull ErlangMacrosDefinition definition, @NotNull Predicate<PsiElement> condition) {
    String name = definition.getName();
    if (name == null || !(definition.getContainingFile() instanceof ErlangFile file)) return false;
    int depth = 0;
    for (PsiElement c = definition.getNextSibling(); c != null; c = c.getNextSibling()) {
      ProgressManager.checkCanceled();
      if (c instanceof ErlangAttribute attribute) {
        ErlangAtomAttribute atom = attribute.getAtomAttribute();
        if (isUndefOf(atom, name)) return false;
        String a = attribute.getIfAtomAttribute() != null ? "if" : atom != null ? atom.getName() : null;
        if ("if".equals(a) || "ifdef".equals(a) || "ifndef".equals(a)) depth++;
        else if ("endif".equals(a)) depth = Math.max(0, depth - 1);
      }
      if (depth > 0 || c instanceof ErlangMacrosDefinition) continue;
      for (ErlangMacros m : PsiTreeUtil.findChildrenOfType(c, ErlangMacros.class)) {
        if (!isInMacroArguments(m, c) && expands(file, m, m, definition, new HashSet<>()) && condition.test(m)) return true;
      }
    }
    return false;
  }

  /** The macro use, expanded at the top-level use {@code at}, expands the target definition (see {@link #isExpandedAfter}). */
  private static boolean expands(@NotNull ErlangFile file, @NotNull ErlangMacros use, @NotNull PsiElement at,
                                 @NotNull ErlangMacrosDefinition target, @NotNull Set<ErlangMacrosDefinition> seen) {
    ErlangMacrosName n = use.getMacrosName();
    if (n == null) return false;
    int arity = arityAfter(ErlangPsiImplUtil.getNameIdentifier(n));
    if (arity == UNKNOWN) return false;
    List<ErlangMacrosDefinition> selected = selectByArity(inForceAt(file, StringUtil.unquoteString(n.getText(), '\''), at), arity);
    if (selected.size() != 1) return false;
    ErlangMacrosDefinition d = selected.get(0);
    if (d == target) return true;
    if (!seen.add(d) || isInConditional(d)) return false;
    for (ErlangMacros m : PsiTreeUtil.findChildrenOfType(d, ErlangMacros.class)) {
      if (!isInMacroArguments(m, d) && expands(file, m, at, target, seen)) return true;
    }
    return false;
  }

  /** The macro use is in the argument list of an earlier macro use of the container. */
  private static boolean isInMacroArguments(@NotNull ErlangMacros use, @NotNull PsiElement container) {
    int at = use.getTextRange().getStartOffset();
    for (ErlangMacros m : PsiTreeUtil.findChildrenOfType(container, ErlangMacros.class)) {
      ErlangMacrosName n = m.getMacrosName();
      if (m == use || n == null || m.getTextRange().getStartOffset() >= at) continue;
      if (argumentsEnd(ErlangPsiImplUtil.getNameIdentifier(n)) > at) return true;
    }
    return false;
  }

  /**
   * The end offset of the argument list after a macro name token, as {@link #arityAfter} reads it: -1 without one,
   * {@link Integer#MAX_VALUE} when it is not closed.
   */
  private static int argumentsEnd(@NotNull PsiElement name) {
    PsiElement next = nextToken(name);
    if (next != null && next.getNode().getElementType() == ErlangTypes.ERL_SINGLE_QUOTE && name.getNode().getElementType() == ErlangTypes.ERL_ATOM_NAME) {
      next = nextToken(next);
    }
    if (next == null || next.getNode().getElementType() != ErlangTypes.ERL_PAR_LEFT) return -1;
    ErlangMacroArgSplitter splitter = new ErlangMacroArgSplitter();
    for (PsiElement t = nextToken(next); t != null; t = nextToken(t)) {
      if (t.getNode().getElementType() == ErlangTypes.ERL_DOT) return Integer.MAX_VALUE;
      if (splitter.next(t.getNode().getElementType(), t.getText()) == ErlangMacroArgSplitter.Step.CLOSE) return t.getTextRange().getEndOffset();
    }
    return Integer.MAX_VALUE;
  }

  /**
   * Epp's "undefined macro" at a use of a feature macro that no -define resolves, with an SDK release that is known to
   * predefine no feature macros (OTP 24 or older). For a use outside -define bodies, and only where it is certain, as
   * {@link #isFeatureMacroUndefined}.
   */
  public static boolean isFeatureMacroMissing(@NotNull PsiElement nameLeaf, @NotNull String name) {
    if (!(nameLeaf.getContainingFile() instanceof ErlangFile file) || file.getFileType() == ErlangFileType.HEADER) return false;
    if (hasFeatureMacros(file) || PsiTreeUtil.getParentOfType(nameLeaf, ErlangMacrosDefinition.class) != null) return false;
    return allIncludesResolve(file) && !isInConditional(nameLeaf) && !isTestedByConditional(file, name);
  }

  private static final int UNDEF_NONE = 0, UNDEF_SURE = 1, UNDEF_MAYBE = 2;

  /**
   * Whether an {@code -undef} of the name, in the file or in a header it includes (directly or not), comes before the use:
   * {@link #UNDEF_SURE} when one of them is outside every conditional of the file, {@link #UNDEF_MAYBE} when all of them
   * are inside conditionals, else {@link #UNDEF_NONE}. For a use inside a {@code -define} body, which epp checks where
   * the macro is expanded, an {@code -undef} after the body counts as before the use only when a use of that macro
   * outside -define bodies and conditionals follows it ({@link #isUsedAfter}); else it gives {@link #UNDEF_MAYBE}. An
   * {@code -undef} in a header is outside the conditionals only when it is outside every conditional of the header and
   * is reached only through includes outside every conditional of their files.
   */
  private static int undefBefore(@NotNull ErlangFile file, @NotNull String name, @NotNull PsiElement use) {
    ErlangMacrosDefinition body = PsiTreeUtil.getParentOfType(use, ErlangMacrosDefinition.class);
    boolean inBody = body != null;
    int at = use.getTextRange().getStartOffset();
    int depth = 0, r = UNDEF_NONE;
    Set<ErlangFile> seen = new HashSet<>();
    seen.add(file);
    for (PsiElement c = file.getFirstChild(); c != null && (inBody || c.getTextRange().getStartOffset() < at); c = c.getNextSibling()) {
      ProgressManager.checkCanceled();
      ErlangInclude include = c instanceof ErlangInclude i ? i : PsiTreeUtil.getChildOfType(c, ErlangInclude.class);
      ErlangIncludeLib includeLib = c instanceof ErlangIncludeLib i ? i : PsiTreeUtil.getChildOfType(c, ErlangIncludeLib.class);
      boolean undef = false;
      if (include != null || includeLib != null) {
        List<ErlangFile> headers = include != null ? ErlangPsiImplUtil.getDirectlyIncludedFiles(include, file)
                                                   : ErlangPsiImplUtil.getDirectlyIncludedFiles(includeLib, file);
        for (ErlangFile h : headers) {
          if (surelyUndefines(file, h, name, new HashSet<>(seen))) undef = true;
          else if (undefines(h, name, new HashSet<>(seen))) r = UNDEF_MAYBE;
        }
      }
      else if (c instanceof ErlangAttribute attribute) {
        ErlangAtomAttribute atom = attribute.getAtomAttribute();
        String a = attribute.getIfAtomAttribute() != null ? "if" : atom != null ? atom.getName() : null;
        if ("if".equals(a) || "ifdef".equals(a) || "ifndef".equals(a)) depth++;
        else if ("endif".equals(a)) depth = Math.max(0, depth - 1);
        else if ("undef".equals(a)) undef = isUndefOf(atom, name);
      }
      if (undef) {
        if (depth == 0 && (c.getTextRange().getStartOffset() < at || isUsedAfter(c, body))) return UNDEF_SURE;
        r = UNDEF_MAYBE;
      }
    }
    return r;
  }

  /**
   * A use of the macro, or of a macro of the file whose body uses it (directly or through further bodies), follows the
   * top-level element of its file, outside every -define body and conditional.
   */
  private static boolean isUsedAfter(@NotNull PsiElement element, @Nullable ErlangMacrosDefinition macro) {
    String name = macro != null ? macro.getName() : null;
    if (name == null || !(element.getContainingFile() instanceof ErlangFile file)) return false;
    Set<String> names = new HashSet<>();
    names.add(name);
    for (boolean added = true; added; ) {
      added = false;
      for (ErlangMacrosDefinition d : file.getMacroses()) {
        ProgressManager.checkCanceled();
        String n = d.getName();
        if (n != null && !names.contains(n) && usesAny(d, names)) added = names.add(n);
      }
    }
    int depth = 0;
    for (PsiElement c = element.getNextSibling(); c != null; c = c.getNextSibling()) {
      ProgressManager.checkCanceled();
      if (c instanceof ErlangAttribute attribute) {
        ErlangAtomAttribute atom = attribute.getAtomAttribute();
        String a = attribute.getIfAtomAttribute() != null ? "if" : atom != null ? atom.getName() : null;
        if ("if".equals(a) || "ifdef".equals(a) || "ifndef".equals(a)) depth++;
        else if ("endif".equals(a)) depth = Math.max(0, depth - 1);
      }
      if (depth == 0 && !(c instanceof ErlangMacrosDefinition) && usesAny(c, names)) return true;
    }
    return false;
  }

  private static boolean usesAny(@NotNull PsiElement element, @NotNull Set<String> names) {
    for (ErlangMacros m : PsiTreeUtil.findChildrenOfType(element, ErlangMacros.class)) {
      ErlangMacrosName n = m.getMacrosName();
      if (n != null && names.contains(StringUtil.unquoteString(n.getText(), '\''))) return true;
    }
    return false;
  }

  /** The header, or a header it includes, has an {@code -undef} of the name. */
  private static boolean undefines(@NotNull ErlangFile file, @NotNull String name, @NotNull Set<ErlangFile> seen) {
    if (!seen.add(file)) return false;
    for (PsiElement c = file.getFirstChild(); c != null; c = c.getNextSibling()) {
      ProgressManager.checkCanceled();
      if (c instanceof ErlangAttribute attribute && isUndefOf(attribute.getAtomAttribute(), name)) return true;
    }
    for (ErlangInclude inc : file.getIncludes()) {
      for (ErlangFile h : ErlangPsiImplUtil.getDirectlyIncludedFiles(inc, file)) if (undefines(h, name, seen)) return true;
    }
    for (ErlangIncludeLib inc : file.getIncludeLibs()) {
      for (ErlangFile h : ErlangPsiImplUtil.getDirectlyIncludedFiles(inc, file)) if (undefines(h, name, seen)) return true;
    }
    return false;
  }

  /**
   * The header, or a header it includes, has an {@code -undef} of the name outside every conditional of the include chain.
   * The branch of an include guard of a header ({@link #takenIncludeGuard}) up to its {@code -else} counts as outside.
   */
  private static boolean surelyUndefines(@NotNull ErlangFile module, @NotNull ErlangFile file, @NotNull String name,
                                         @NotNull Set<ErlangFile> seen) {
    if (!seen.add(file)) return false;
    ErlangAttribute guard = takenIncludeGuard(module, file);
    boolean inGuard = false;
    int depth = 0;
    for (PsiElement c = file.getFirstChild(); c != null; c = c.getNextSibling()) {
      ProgressManager.checkCanceled();
      int open = inGuard ? depth - 1 : depth;
      ErlangInclude include = c instanceof ErlangInclude i ? i : PsiTreeUtil.getChildOfType(c, ErlangInclude.class);
      ErlangIncludeLib includeLib = c instanceof ErlangIncludeLib i ? i : PsiTreeUtil.getChildOfType(c, ErlangIncludeLib.class);
      if (include != null || includeLib != null) {
        if (open > 0) continue;
        List<ErlangFile> headers = include != null ? ErlangPsiImplUtil.getDirectlyIncludedFiles(include, file)
                                                   : ErlangPsiImplUtil.getDirectlyIncludedFiles(includeLib, file);
        for (ErlangFile h : headers) if (surelyUndefines(module, h, name, seen)) return true;
      }
      else if (c instanceof ErlangAttribute attribute) {
        ErlangAtomAttribute atom = attribute.getAtomAttribute();
        String a = attribute.getIfAtomAttribute() != null ? "if" : atom != null ? atom.getName() : null;
        if (c == guard) inGuard = true;
        if (inGuard && depth == 1 && (attribute.getElseAtomAttribute() != null || "elif".equals(a))) inGuard = false;
        if ("if".equals(a) || "ifdef".equals(a) || "ifndef".equals(a)) depth++;
        else if ("endif".equals(a)) {
          depth = Math.max(0, depth - 1);
          if (depth == 0) inGuard = false;
        }
        else if (open == 0 && isUndefOf(atom, name)) return true;
      }
    }
    return false;
  }

  /**
   * The {@code -ifndef(G)} of an include guard of the header that epp takes when the module includes it first: the first
   * form of the header, directly followed by a {@code -define} of G, where G is not predefined and the module sees no
   * other definition of G (in itself or in any header it includes).
   */
  private static @Nullable ErlangAttribute takenIncludeGuard(@NotNull ErlangFile module, @NotNull ErlangFile header) {
    if (!(nextForm(header.getFirstChild()) instanceof ErlangAttribute attribute)) return null;
    ErlangAtomAttribute atom = attribute.getAtomAttribute();
    if (atom == null || !"ifndef".equals(atom.getName())) return null;
    ErlangMacrosName m = PsiTreeUtil.getChildOfType(atom, ErlangMacrosName.class);
    String guard = m != null ? StringUtil.unquoteString(m.getText(), '\'') : null;
    if (guard == null || ErlangMacroExpander.PREDEFINED.contains(guard)) return null;
    if (!(nextForm(attribute.getNextSibling()) instanceof ErlangMacrosDefinition d) || !guard.equals(d.getName())) return null;
    List<ErlangMacrosDefinition> all = candidates(module, guard);
    return all.size() == 1 && all.get(0) == d ? attribute : null;
  }

  private static @Nullable PsiElement nextForm(@Nullable PsiElement e) {
    while (e instanceof PsiWhiteSpace || e instanceof PsiComment) e = e.getNextSibling();
    return e;
  }

  private static boolean isUndefOf(@Nullable ErlangAtomAttribute atom, @NotNull String name) {
    if (atom == null || !"undef".equals(atom.getName())) return false;
    ErlangMacrosName m = PsiTreeUtil.getChildOfType(atom, ErlangMacrosName.class);
    return m != null && name.equals(StringUtil.unquoteString(m.getText(), '\''));
  }

  /**
   * The element is in a top-level form inside an {@code -if}, {@code -ifdef} or {@code -ifndef} branch of its file.
   * The condition of such a directive is not inside the branch it guards: epp evaluates it whenever it reaches the
   * directive.
   */
  public static boolean isInConditional(@NotNull PsiElement element) {
    if (!(element.getContainingFile() instanceof ErlangFile file)) return false;
    int at = element.getTextRange().getStartOffset(), depth = 0;
    for (PsiElement c = file.getFirstChild(); c != null && c.getTextRange().getEndOffset() <= at; c = c.getNextSibling()) {
      if (!(c instanceof ErlangAttribute attribute)) continue;
      ErlangAtomAttribute atom = attribute.getAtomAttribute();
      String a = attribute.getIfAtomAttribute() != null ? "if" : atom != null ? atom.getName() : null;
      if ("if".equals(a) || "ifdef".equals(a) || "ifndef".equals(a)) depth++;
      else if ("endif".equals(a)) depth = Math.max(0, depth - 1);
    }
    return depth > 0;
  }

  /** An {@code -ifdef} or {@code -ifndef} of the file or of a header it includes (directly or not) tests the name. */
  public static boolean isTestedByConditional(@NotNull ErlangFile file, @NotNull String name) {
    return isTestedByConditional(file, name, new HashSet<>());
  }

  private static boolean isTestedByConditional(@NotNull ErlangFile file, @NotNull String name, @NotNull Set<ErlangFile> seen) {
    if (!seen.add(file)) return false;
    for (PsiElement c = file.getFirstChild(); c != null; c = c.getNextSibling()) {
      if (!(c instanceof ErlangAttribute attribute) || attribute.getAtomAttribute() == null) continue;
      ErlangAtomAttribute atom = attribute.getAtomAttribute();
      if (!"ifdef".equals(atom.getName()) && !"ifndef".equals(atom.getName())) continue;
      ErlangMacrosName m = PsiTreeUtil.getChildOfType(atom, ErlangMacrosName.class);
      if (m != null && name.equals(StringUtil.unquoteString(m.getText(), '\''))) return true;
    }
    for (ErlangInclude inc : file.getIncludes()) {
      for (ErlangFile h : ErlangPsiImplUtil.getDirectlyIncludedFiles(inc, file)) if (isTestedByConditional(h, name, seen)) return true;
    }
    for (ErlangIncludeLib inc : file.getIncludeLibs()) {
      for (ErlangFile h : ErlangPsiImplUtil.getDirectlyIncludedFiles(inc, file)) if (isTestedByConditional(h, name, seen)) return true;
    }
    return false;
  }

  /** Every include of the file, and of the headers it includes, resolves to a file (cached until a PSI change). */
  public static boolean allIncludesResolve(@NotNull ErlangFile file) {
    return CachedValuesManager.getCachedValue(file, () -> CachedValueProvider.Result.create(
      allIncludesResolve(file, new HashSet<>()), PsiModificationTracker.MODIFICATION_COUNT));
  }

  private static boolean allIncludesResolve(@NotNull ErlangFile file, @NotNull Set<ErlangFile> seen) {
    if (!seen.add(file)) return true;
    for (ErlangInclude inc : file.getIncludes()) {
      List<ErlangFile> r = ErlangPsiImplUtil.getDirectlyIncludedFiles(inc, file);
      if (r.isEmpty() || !allIncludesResolve(r.get(0), seen)) return false;
    }
    for (ErlangIncludeLib inc : file.getIncludeLibs()) {
      List<ErlangFile> r = ErlangPsiImplUtil.getDirectlyIncludedFiles(inc, file);
      if (r.isEmpty() || !allIncludesResolve(r.get(0), seen)) return false;
    }
    return true;
  }

  /**
   * Epp's "redefining macro": a second definition of the same name and arity. Only where it is certain: both
   * definitions in this file, outside any conditional, with no {@code -undef} of the name (at any depth) and no
   * include between them (a header may undefine it). In a module, epp's predefined {@code FEATURE_ENABLED(F)} and
   * {@code FEATURE_AVAILABLE(F)} (OTP 25 and newer, or an unknown release) count as definitions before the first form;
   * in a header the modules that include it are unknown.
   */
  public static boolean isRedefinition(@NotNull ErlangMacrosDefinition d) {
    if (!(d.getContainingFile() instanceof ErlangFile file)) return false;
    return CachedValuesManager.getCachedValue(file, () -> CachedValueProvider.Result.create(
      computeRedefinitions(file), file, ProjectRootManager.getInstance(file.getProject()))).contains(d);
  }

  private static @NotNull Set<ErlangMacrosDefinition> computeRedefinitions(@NotNull ErlangFile file) {
    Set<ErlangMacrosDefinition> r = new HashSet<>();
    Map<String, Set<Integer>> seen = new HashMap<>();
    if (file.getFileType() != ErlangFileType.HEADER && hasFeatureMacros(file)) {
      seen.put("FEATURE_ENABLED", new HashSet<>(Set.of(1)));
      seen.put("FEATURE_AVAILABLE", new HashSet<>(Set.of(1)));
    }
    int depth = 0;
    for (PsiElement c = file.getFirstChild(); c != null; c = c.getNextSibling()) {
      if (c instanceof ErlangMacrosDefinition d) {
        String name = d.getName();
        if (name != null && depth == 0 && !seen.computeIfAbsent(name, k -> new HashSet<>()).add(arity(d))) r.add(d);
        continue;
      }
      if (c instanceof ErlangInclude || c instanceof ErlangIncludeLib ||
          PsiTreeUtil.getChildOfType(c, ErlangInclude.class) != null ||
          PsiTreeUtil.getChildOfType(c, ErlangIncludeLib.class) != null) {
        seen.clear();
        continue;
      }
      if (!(c instanceof ErlangAttribute attribute)) continue;
      if (attribute.getIfAtomAttribute() != null) {
        depth++;
        continue;
      }
      ErlangAtomAttribute atom = attribute.getAtomAttribute();
      if (atom == null) continue;
      switch (atom.getName()) {
        case "ifdef", "ifndef" -> depth++;
        case "endif" -> depth = Math.max(0, depth - 1);
        case "undef" -> {
          ErlangMacrosName m = PsiTreeUtil.getChildOfType(atom, ErlangMacrosName.class);
          if (m == null) seen.clear();
          else seen.remove(StringUtil.unquoteString(m.getText(), '\''));
        }
        default -> {
        }
      }
    }
    return r;
  }

  /** Epp predefines the feature macros: the SDK release is OTP 25 or newer, or unknown. */
  private static boolean hasFeatureMacros(@NotNull PsiElement element) {
    ErlangSdkRelease release = ErlangSdkType.getSdkRelease(element);
    return release == null || release.isNewerOrEqualTo(ErlangSdkRelease.V_25_0);
  }

  /** Number of parameters, or {@link #NO_ARGUMENTS} without a parameter list. */
  public static int arity(@NotNull ErlangMacrosDefinition d) {
    ErlangArgumentDefinitionList list = d.getArgumentDefinitionList();
    return list == null ? NO_ARGUMENTS : list.getArgumentDefinitionList().size();
  }

  /**
   * The number of arguments after a macro name token, counted on the tokens (the tree there may be bare tokens) as
   * epp's macro_arg splits them ({@link ErlangMacroArgSplitter}).
   */
  public static int arityAfter(@NotNull PsiElement name) {
    PsiElement next = nextToken(name);
    if (next != null && next.getNode().getElementType() == ErlangTypes.ERL_SINGLE_QUOTE && name.getNode().getElementType() == ErlangTypes.ERL_ATOM_NAME) {
      next = nextToken(next);
    }
    if (next == null || next.getNode().getElementType() != ErlangTypes.ERL_PAR_LEFT) return NO_ARGUMENTS;
    ErlangMacroArgSplitter splitter = new ErlangMacroArgSplitter();
    int separators = 0;
    boolean any = false;
    for (PsiElement t = nextToken(next); t != null; t = nextToken(t)) {
      var type = t.getNode().getElementType();
      if (type == ErlangTypes.ERL_DOT) return UNKNOWN;
      ErlangMacroArgSplitter.Step step = splitter.next(type, t.getText());
      if (step == ErlangMacroArgSplitter.Step.CLOSE) return any ? separators + 1 : 0;
      any = true;
      if (step == ErlangMacroArgSplitter.Step.SEPARATOR) separators++;
    }
    return UNKNOWN;
  }

  private static @Nullable PsiElement nextToken(@NotNull PsiElement e) {
    PsiElement n = PsiTreeUtil.nextLeaf(e);
    while (n != null && (n instanceof PsiWhiteSpace || n instanceof PsiComment || n.getTextLength() == 0)) n = PsiTreeUtil.nextLeaf(n);
    return n;
  }

  /**
   * The element of a macro name with the given text: a variable, an atom, or a quoted atom when the name needs quotes;
   * null when no macro can have that name.
   */
  public static @Nullable PsiElement nameElement(@NotNull Project project, @NotNull String name) {
    String[] candidates = name.indexOf('\r') >= 0 ? new String[]{quoteMacroName(name)} : new String[]{name, quoteMacroName(name)};
    for (String text : candidates) {
      try {
        if (ErlangElementFactory.createMacrosFromText(project, text) instanceof ErlangMacrosName m && m.getText().equals(text)) {
          if (m.getVar() != null) return m.getVar();
          if (m.getAtom() != null) return m.getAtom();
        }
      }
      catch (Exception ignore) {
      }
    }
    return null;
  }

  private static @NotNull String quoteMacroName(@NotNull String name) {
    StringBuilder sb = new StringBuilder(name.length() + 2);
    sb.append('\'');
    for (int i = 0; i < name.length(); i++) {
      char c = name.charAt(i);
      switch (c) {
        case '\\' -> sb.append("\\\\");
        case '\'' -> sb.append("\\'");
        case '\n' -> sb.append("\\n");
        case '\r' -> sb.append("\\r");
        default -> sb.append(c);
      }
    }
    sb.append('\'');
    return sb.toString();
  }

  /**
   * Renames a name token that the tree keeps bare (a macro use the parser did not read, a name in a raw
   * {@code -define} body): the token and its quotes, if any, are replaced by the new name, quoted when it needs quotes.
   * False, with nothing changed, when no name element can be made of the new name.
   */
  public static boolean renameBareName(@NotNull PsiElement nameLeaf, @NotNull String newName) {
    PsiElement replacement = nameElement(nameLeaf.getProject(), newName);
    if (replacement == null) return false;
    PsiElement prev = PsiTreeUtil.prevLeaf(nameLeaf), next = PsiTreeUtil.nextLeaf(nameLeaf);
    boolean quoted = prev != null && next != null && prev.getNode().getElementType() == ErlangTypes.ERL_SINGLE_QUOTE &&
                     next.getNode().getElementType() == ErlangTypes.ERL_SINGLE_QUOTE;
    PsiElement first = quoted ? prev : nameLeaf;
    first.getParent().addBefore(replacement, first);
    if (quoted) {
      prev.delete();
      next.delete();
    }
    nameLeaf.delete();
    return true;
  }

  /** A single name token (a variable or an unquoted atom) with the given text, or null when it would need quotes. */
  static @Nullable PsiElement nameToken(@NotNull Project project, @NotNull String name) {
    try {
      PsiElement e = ErlangElementFactory.createMacrosFromText(project, name);
      if (!(e instanceof ErlangMacrosName m)) return null;
      if (m.getVar() != null) return m.getVar();
      if (m.getAtom() != null && m.getAtom().getFirstChild() == m.getAtom().getLastChild()) return m.getAtom().getFirstChild();
    }
    catch (Exception ignore) {
    }
    return null;
  }
}
