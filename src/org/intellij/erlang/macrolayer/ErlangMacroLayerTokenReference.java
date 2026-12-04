package org.intellij.erlang.macrolayer;

import com.intellij.lang.ASTNode;
import com.intellij.psi.util.PsiModificationTracker;
import com.intellij.psi.util.CachedValue;
import com.intellij.openapi.vfs.VirtualFileManager;
import com.intellij.openapi.util.ModificationTracker;
import com.intellij.openapi.util.Key;
import com.intellij.openapi.roots.ProjectRootManager;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.project.DumbService;
import com.intellij.lang.parser.GeneratedParserUtilBase;
import com.intellij.openapi.util.TextRange;
import com.intellij.psi.*;
import com.intellij.psi.impl.source.PostprocessReformattingAspect;
import com.intellij.psi.impl.source.resolve.reference.impl.PsiMultiReference;
import com.intellij.psi.tree.IElementType;
import com.intellij.psi.tree.TokenSet;
import com.intellij.psi.util.CachedValueProvider;
import com.intellij.psi.util.CachedValuesManager;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.util.ArrayUtil;
import com.intellij.util.IncorrectOperationException;
import com.intellij.util.SmartList;
import org.intellij.erlang.ErlangParserDefinition;
import org.intellij.erlang.ErlangTypes;
import org.intellij.erlang.parser.ErlangLexer;
import org.intellij.erlang.parser.macro.ErlangMacroExpander;
import org.intellij.erlang.parser.macro.ErlangMacroExpander.Form;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.psi.impl.ErlangElementFactory;
import org.intellij.erlang.psi.impl.ErlangMacroResolve;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.concurrent.atomic.AtomicLong;

/**
 * A name token of the edited file that the main tree gives no reference, but that has one in the expanded
 * copy: {@code foo} in {@code foo?PAR} (with {@code -define(PAR, ())}) is a plain atom in the main tree and the name
 * of a call of {@code foo/0} in the copy; a record field name in the arguments of a macro that builds record fields;
 * a token that error recovery left bare. The reference stands on the token in the main tree and resolves through the
 * copy's reference at the same token, mapped back to real elements.
 * <p>
 * Candidates (structure only, no copy): the name of a standalone atom (the main tree's atom reference resolves to
 * nothing), and a bare atom or variable token (no element of its own) that is not the name of a bare macro use. Only
 * in a top-level form with a use of a visible macro, outside {@code -define}, and not in a form of the source that is
 * over the cap whatever its macros expand to. The copy is asked only when the reference
 * is resolved and the round-5 gate sends the form to the copy, through the same entry point and refusal rules as the
 * other questions of the layer.
 */
public final class ErlangMacroLayerTokenReference extends PsiPolyVariantReferenceBase<PsiElement> {
  /** Construction and resolve calls (tests: a search in an over-cap form needs neither). */
  static final AtomicLong CREATED = new AtomicLong();
  static final AtomicLong RESOLVE_CALLS = new AtomicLong();

  private static final TokenSet SKIPPED = TokenSet.orSet(ErlangParserDefinition.COMMENTS, TokenSet.create(TokenType.WHITE_SPACE));
  private static final TokenSet NAMES = TokenSet.create(ErlangTypes.ERL_VAR, ErlangTypes.ERL_ATOM_NAME);

  private static final Key<CachedValue<PsiReference[]>> REFERENCES = Key.create("erlang.macro.layer.token.references");

  private final @NotNull PsiElement myLeaf;

  private ErlangMacroLayerTokenReference(@NotNull PsiElement host, @NotNull PsiElement leaf) {
    super(host, TextRange.from(leaf.getTextRange().getStartOffset() - host.getTextRange().getStartOffset(), leaf.getTextLength()));
    myLeaf = leaf;
    CREATED.incrementAndGet();
  }

  /** The references of the host's candidate tokens (empty when the layer is off or the token's form needs no copy). */
  public static PsiReference @NotNull [] find(@NotNull PsiElement host) {
    if (!ErlangMacroLayer.isEnabled() || ErlangMacroLayer.noReadAccess()) return PsiReference.EMPTY_ARRAY;
    if (host instanceof ErlangAtom) return references(host); // one leaf at most
    if (!ErlangMacroLayerHosts.mayHostToken(host)) return PsiReference.EMPTY_ARRAY;
    // the file is asked at every occurrence of a search: without a candidate (all of them in forms over the cap) it
    // answers no before the questions to the table
    if (host instanceof PsiFile f && fileCandidates(f).isEmpty()) return PsiReference.EMPTY_ARRAY;
    // without a layer file (dumb mode, a header, a copy) every token of the host is answered no
    ErlangFile file = ErlangMacroLayer.layerFile(host);
    if (file == null) return PsiReference.EMPTY_ARRAY;
    // answers from the last table are not kept
    if (ErlangMacroLayerTables.hasOnlyAStaleTable(file)) return references(host);
    // find usages asks every ancestor of every occurrence: a host with many tokens answers from the cache. The answer
    // depends on the tree and on the table, which holds until the PSI, the VFS structure or the roots change; it is
    // kept only when it came from a valid table (none on the UI thread, none when the build was refused).
    return CachedValuesManager.getManager(host.getProject()).getCachedValue(host, REFERENCES, () -> {
      PsiReference[] refs = references(host);
      Project project = host.getProject();
      return ErlangMacroLayerTables.hasAValidTable(file)
             ? CachedValueProvider.Result.create(refs, PsiModificationTracker.getInstance(project), VirtualFileManager.VFS_STRUCTURE_MODIFICATIONS,
                                                 ProjectRootManager.getInstance(project), DumbService.getInstance(project).getModificationTracker(),
                                                 ErlangMacroLayer.modeTracker())
             : CachedValueProvider.Result.create(refs, ModificationTracker.EVER_CHANGED);
    }, false);
  }

  private static PsiReference @NotNull [] references(@NotNull PsiElement host) {
    List<PsiElement> leaves;
    if (host instanceof PsiFile file) leaves = fileCandidates(file);
    else {
      PsiElement hostForm = host instanceof ErlangAtom ? null : ErlangMacroLayer.topForm(host);
      leaves = hostForm != null && inFormOverCap(hostForm) ? List.of() : candidates(host);
    }
    if (leaves.isEmpty()) return PsiReference.EMPTY_ARRAY;
    List<PsiReference> r = new SmartList<>();
    PsiElement lastForm = null;
    boolean lastAnswer = false, first = true;
    for (PsiElement leaf : leaves) {
      ErlangMacroLayerHosts.LEAF_VISITS.incrementAndGet();
      PsiElement form = ErlangMacroLayer.topForm(leaf);
      if (first || form != lastForm) {
        first = false;
        lastForm = form;
        lastAnswer = inFormWithUse(leaf, form);
      }
      // an atom is asked often, and alone: the check of its form's size comes last, only for an atom that may get one
      if (lastAnswer && (!(host instanceof ErlangAtom) || !inFormOverCap(form))) r.add(new ErlangMacroLayerTokenReference(host, leaf));
    }
    return r.isEmpty() ? PsiReference.EMPTY_ARRAY : r.toArray(PsiReference.EMPTY_ARRAY);
  }

  private static @NotNull List<PsiElement> fileCandidates(@NotNull PsiFile file) {
    return CachedValuesManager.getCachedValue(file, () -> CachedValueProvider.Result.create(
      candidates(file), file, ProjectRootManager.getInstance(file.getProject())));
  }

  /**
   * The top-level element lies in a form of the source that the copy never expands, whatever its macros expand to: the
   * form is over the cap. The copy never answers there, and a long list after a bare use made one reference per
   * element, resolved at every occurrence of a search (#1452). Depends on the text only (and on the lexer, which
   * follows the SDK).
   */
  private static boolean inFormOverCap(@Nullable PsiElement form) {
    PsiFile file = form == null ? null : form.getContainingFile();
    if (file == null) return false;
    int[] ranges = CachedValuesManager.getCachedValue(file, () -> CachedValueProvider.Result.create(
      ErlangMacroExpander.formsOverCap(file.getText(), new ErlangLexer(file.getProject()), ErlangMacroLayer.formCap()),
      file, ProjectRootManager.getInstance(file.getProject())));
    if (ranges.length == 0) return false;
    TextRange range = form.getTextRange();
    int lo = 0, hi = ranges.length / 2;
    while (lo < hi) {
      int mid = (lo + hi) >>> 1;
      if (ranges[2 * mid + 1] <= range.getStartOffset()) lo = mid + 1;
      else hi = mid;
    }
    return lo < ranges.length / 2 && ranges[2 * lo] <= range.getStartOffset() && range.getEndOffset() <= ranges[2 * lo + 1];
  }

  /**
   * Adds the references of {@code tokens} (a result of {@link #find}) whose range holds {@code offset}, in order. The
   * ranges follow the tokens: sorted and disjoint, so a binary search finds them (at most two: one ends at the offset,
   * the next starts there).
   */
  public static void addAt(PsiReference @NotNull [] tokens, int offset, @NotNull List<? super PsiReference> out) {
    int lo = 0, hi = tokens.length;
    while (lo < hi) {
      int mid = (lo + hi) >>> 1;
      if (tokens[mid].getRangeInElement().getStartOffset() <= offset) lo = mid + 1;
      else hi = mid;
    }
    int from = lo;
    while (from > 0 && tokens[from - 1].getRangeInElement().getEndOffset() >= offset) from--;
    for (int i = from; i < lo; i++) out.add(tokens[i]);
  }

  /** The host's own references followed by the token references it holds. */
  public static PsiReference @NotNull [] append(@NotNull PsiElement host, PsiReference @NotNull [] own) {
    PsiReference[] tokens = find(host);
    return tokens.length == 0 ? own : ArrayUtil.mergeArrays(own, tokens);
  }

  private static @NotNull List<PsiElement> candidates(@NotNull PsiElement host) {
    if (host instanceof ErlangAtom atom) {
      if (!(atom.getParent() instanceof ErlangQAtom q) || !ErlangPsiImplUtil.standaloneAtom(q) && !isNameOfASplitPiece(q)) return List.of();
      PsiElement name = atom.getNameIdentifier();
      return name.getNode().getElementType() == ErlangTypes.ERL_ATOM_NAME ? List.of(name) : List.of();
    }
    ASTNode node = host.getNode();
    if (node == null || !hasForeignChild(node)) return List.of();
    List<ASTNode> seq = new ArrayList<>();
    if (host instanceof PsiFile) {
      for (ASTNode c = node.getFirstChildNode(); c != null; c = c.getTreeNext()) {
        if (!SKIPPED.contains(c.getElementType()) && inFormOverCap(c.getPsi())) seq.add(null);
        else collectChild(c, seq, false, true);
      }
    }
    else collect(node, seq, false);
    List<PsiElement> r = new SmartList<>();
    for (int i = 0; i < seq.size(); i++) {
      ASTNode n = seq.get(i);
      if (n == null || !NAMES.contains(n.getElementType())) continue;
      ASTNode prev = i > 0 ? seq.get(i - 1) : null;
      if (prev != null && (prev.getElementType() == ErlangTypes.ERL_QMARK ||
                           prev.getElementType() == ErlangTypes.ERL_SINGLE_QUOTE && i > 1 && seq.get(i - 2) != null &&
                           seq.get(i - 2).getElementType() == ErlangTypes.ERL_QMARK)) {
        continue; // the name of a bare macro use: ErlangBareMacroReference
      }
      if (isAttributeName(n.getPsi())) continue;
      r.add(n.getPsi());
    }
    return r;
  }

  /**
   * The name of a function clause in a top-level piece that continues a form the recovery split
   * ({@code reverse} in {@code lists?COLON reverse(L).} or {@code ?LISTS reverse(L).}): no function of the source is
   * declared there; in the expansion the name is a call.
   */
  private static boolean isNameOfASplitPiece(@NotNull ErlangQAtom q) {
    if (!(q.getParent() instanceof ErlangFunctionClause clause) || clause.getQAtom() != q) return false;
    PsiElement form = ErlangMacroLayer.topForm(q);
    PsiElement prev = form == null ? null : PsiTreeUtil.skipWhitespacesAndCommentsBackward(form);
    return prev != null && !ErlangMacroLayer.endsSourceForm(prev);
  }

  /** {@code export} in {@code -export(...)}: the name of an attribute, a keyword of the form. */
  private static boolean isAttributeName(@NotNull PsiElement leaf) {
    PsiElement prev = PsiTreeUtil.prevVisibleLeaf(leaf);
    if (prev == null || prev.getNode().getElementType() != ErlangTypes.ERL_OP_MINUS) return false;
    PsiElement form = ErlangMacroLayer.topForm(prev);
    return form != null && PsiTreeUtil.firstChild(form) == prev;
  }

  private static boolean hasForeignChild(@NotNull ASTNode node) {
    ErlangMacroLayerHosts.CHILD_SCANS.incrementAndGet();
    return mayHoldToken(node, false);
  }

  /**
   * A direct child is an error element, a dummy block or a bare name token: the node may hold a token reference.
   * With {@code skipAttributeName}, the name of an attribute ({@code record} in {@code -record(...)}) does not count:
   * {@link #candidates} drops it anyway.
   */
  static boolean mayHoldToken(@NotNull ASTNode node, boolean skipAttributeName) {
    for (ASTNode c = node.getFirstChildNode(); c != null; c = c.getTreeNext()) {
      IElementType t = c.getElementType();
      if (skipAttributeName && isAttributeNameOfTopForm(node, c)) continue;
      if (isForeign(t) || c.getFirstChildNode() == null && NAMES.contains(t) && !(c.getTreeParent().getPsi() instanceof ErlangAtom) &&
                          !(c.getTreeParent().getPsi() instanceof ErlangQVar) && !(c.getTreeParent().getPsi() instanceof ErlangMacrosName)) {
        return true;
      }
    }
    return false;
  }
  /** The child is the name right after the leading {@code -} of a top-level form: {@link #isAttributeName} is true for it. */
  private static boolean isAttributeNameOfTopForm(@NotNull ASTNode form, @NotNull ASTNode child) {
    ASTNode first = form.getFirstChildNode();
    if (first == null || first == child || first.getElementType() != ErlangTypes.ERL_OP_MINUS) return false;
    if (form.getTreeParent() == null || !(form.getTreeParent().getPsi() instanceof PsiFile)) return false;
    ASTNode prev = child.getTreePrev();
    while (prev != null && (prev.getPsi() instanceof PsiWhiteSpace || prev.getPsi() instanceof PsiComment)) prev = prev.getTreePrev();
    return prev == first;
  }


  private static boolean isForeign(@NotNull IElementType t) {
    return t == TokenType.ERROR_ELEMENT || t == GeneratedParserUtilBase.DUMMY_BLOCK;
  }

  /** Bare significant leaves of the host and of its error elements and dummy blocks; null for an element between them. */
  private static void collect(@NotNull ASTNode node, @NotNull List<ASTNode> out, boolean foreign) {
    boolean ownNames = !(node.getPsi() instanceof ErlangAtom) && !(node.getPsi() instanceof ErlangQVar) &&
                       !(node.getPsi() instanceof ErlangMacrosName);
    for (ASTNode c = node.getFirstChildNode(); c != null; c = c.getTreeNext()) collectChild(c, out, foreign, ownNames);
  }

  private static void collectChild(@NotNull ASTNode c, @NotNull List<ASTNode> out, boolean foreign, boolean ownNames) {
    IElementType t = c.getElementType();
    if (c.getFirstChildNode() == null && !isForeign(t)) {
      if (!SKIPPED.contains(t) && c.getTextLength() > 0) out.add(ownNames || foreign ? c : null);
    }
    else if (isForeign(t)) collect(c, out, true);
    else out.add(null);
  }

  /**
   * The token lies in a top-level form, outside -define, with a use of a macro the file sees: the reference exists
   * there whatever the gate says (so that the narrow and the wide gate give the same references), and resolves through
   * the copy only when the gate sends the form to it ({@link #answer}). Never builds a copy.
   */
  private static boolean inFormWithUse(@NotNull PsiElement leaf, @Nullable PsiElement form) {
    if (form == null) return false;
    ErlangFile file = ErlangMacroLayer.layerFile(leaf);
    if (file == null) return false;
    if (PsiTreeUtil.getParentOfType(leaf, ErlangMacrosDefinition.class, false) != null) return false;
    // The valid table or the last one, never a new one (no wait, no refusal)
    Boolean uses = ErlangMacroLayer.formUsesMacroNoWait(file, form);
    if (uses != null) return uses;
    ErlangMacroLayer.Table t = ErlangMacroLayer.table(file);
    if (t == null || t.refusal != null || t.names.isEmpty()) return false;
    return ErlangMacroLayer.formUsesMacro(t, form);
  }

  /** The round-5 gate sends the token's form to the copy. Never builds a copy. */
  private static boolean formNeedsCopy(@NotNull ErlangFile file, @NotNull PsiElement leaf) {
    ErlangMacroLayer.Table t = ErlangMacroLayer.table(file);
    if (t == null || t.refusal != null || t.names.isEmpty()) return false;
    if (!ErlangMacroLayer.isGateWide() && !ErlangMacroLayer.anyFormNeedsCopy(file, t)) return false;
    return ErlangMacroLayer.formNeedsCopy(t, ErlangMacroLayer.topForm(leaf));
  }

  public @NotNull PsiElement getToken() {
    return myLeaf;
  }

  @Override
  public @NotNull String getCanonicalText() {
    return myLeaf.getText();
  }

  @Override
  public ResolveResult @NotNull [] multiResolve(boolean incompleteCode) {
    RESOLVE_CALLS.incrementAndGet();
    if (mainTreeResolves(myElement)) return ResolveResult.EMPTY_ARRAY;
    Answer a = answer(myLeaf, "token");
    return a == null ? ResolveResult.EMPTY_ARRAY : a.results;
  }

  /**
   * The main tree already gives the atom a target (a reference of a provider: the function of {@code rpc:call(N, m, f,
   * [])}, the record of {@code is_record(X, r)}, ...): the token reference answers only where the main tree has none.
   */
  private static boolean mainTreeResolves(@NotNull PsiElement host) {
    if (!(host instanceof ErlangAtom) || !(host.getParent() instanceof ErlangQAtom q)) return false;
    PsiReference r = q.getReference();
    if (r == null) return false;
    if (r instanceof PsiPolyVariantReference p) return p.multiResolve(false).length > 0;
    return r.resolve() != null;
  }

  @Override
  public boolean isReferenceTo(@NotNull PsiElement element) {
    PsiManager manager = getElement().getManager();
    for (ResolveResult r : multiResolve(false)) {
      PsiElement e = r.getElement();
      if (manager.areElementsEquivalent(e, element)) return true;
      if (e instanceof PsiNameIdentifierOwner o && manager.areElementsEquivalent(o.getNameIdentifier(), element)) return true;
    }
    return false;
  }

  @Override
  public PsiElement handleElementRename(@NotNull String newElementName) throws IncorrectOperationException {
    if (myElement instanceof ErlangAtom atom) return ErlangPsiImplUtil.setName(atom, newElementName);
    PsiElement replacement = tokenOf(newElementName);
    if (replacement != null && replacement.getNode().getElementType() == myLeaf.getNode().getElementType()) {
      // only the token changes: the formatter would re-indent a bare token of a top-level error or dummy block
      PostprocessReformattingAspect.getInstance(myLeaf.getProject()).disablePostprocessFormattingInside(() -> {
        myLeaf.replace(replacement);
      });
      return myElement;
    }
    // an atom name that needs quotes now (or had them): the name and its quotes
    PsiElement name = ErlangMacroResolve.nameElement(myLeaf.getProject(), newElementName);
    if (myLeaf.getNode().getElementType() == ErlangTypes.ERL_ATOM_NAME && name instanceof ErlangAtom &&
        ErlangMacroResolve.renameBareName(myLeaf, newElementName)) {
      return myElement;
    }
    throw new IncorrectOperationException("Cannot rename " + myLeaf.getText() + " to " + newElementName + " here");
  }

  private @Nullable PsiElement tokenOf(@NotNull String name) {
    try {
      PsiElement e = ErlangElementFactory.createMacrosFromText(myLeaf.getProject(), name);
      if (!(e instanceof ErlangMacrosName m)) return null;
      if (m.getVar() != null) return m.getVar();
      if (m.getAtom() != null && m.getAtom().getFirstChild() == m.getAtom().getLastChild()) return m.getAtom().getFirstChild();
    }
    catch (Exception ignore) {
    }
    return null;
  }

  @Override
  public Object @NotNull [] getVariants() {
    return EMPTY_ARRAY;
  }

  @Override
  public String toString() {
    return "ErlangMacroLayerTokenReference(" + myLeaf.getText() + ")";
  }

  // ------------------------------------------------------------------------------------------------ the copy's answer

  /** The copy's reference at a token and its real targets. {@code copyReference} lives in the copy: never let it out. */
  record Answer(@NotNull PsiReference copyReference, @NotNull ResolveResult @NotNull [] results) {
  }

  private static final Object NONE = new Object();

  /**
   * The reference of the copy at the token (same start, same text) in a clean expanded form, with its targets
   * mapped to real elements; null when the copy is not there, the form is not clean, or no reference stands there.
   */
  static @Nullable Answer answer(@NotNull PsiElement leaf, @NotNull String trigger) {
    ErlangFile file = ErlangMacroLayer.layerFile(leaf);
    if (file == null || !formNeedsCopy(file, leaf)) return null;
    ErlangMacroLayerLog.query(trigger, file.getName());
    ErlangMacroLayer.Copy copy = ErlangMacroLayer.getCopy(file, trigger);
    if (copy == null || copy.copyFile == null) return null;
    String key = "t" + leaf.getTextRange().getStartOffset();
    Object cached = copy.answers().get(key);
    if (cached != null) return cached == NONE ? null : (Answer)cached;
    Answer a = compute(copy, leaf, file);
    copy.answers().put(key, a == null ? NONE : a);
    return a;
  }

  private static @Nullable Answer compute(@NotNull ErlangMacroLayer.Copy copy, @NotNull PsiElement leaf, @NotNull ErlangFile file) {
    TextRange abs = leaf.getTextRange();
    String text = leaf.getText();
    PsiReference first = null;
    LinkedHashSet<PsiElement> targets = new LinkedHashSet<>();
    for (int e : copy.toCopyOffsets(abs)) {
      Form form = copy.expansion.formAtExpanded(e);
      if (!copy.isClean(form)) continue;
      PsiReference found = copy.copyFile.findReferenceAt(e);
      if (found == null) continue;
      for (PsiReference c : found instanceof PsiMultiReference m ? m.getReferences() : new PsiReference[]{found}) {
        // the atom's own reference (its providers: rpc:call(N, m, f, A), is_record(X, r), ...) is master's, also in the
        // main tree: only the roles that the expansion gives count
        if (c instanceof PsiMultiReference || c.getElement() instanceof ErlangQAtom) continue;
        TextRange cabs = c.getRangeInElement().shiftRight(c.getElement().getTextRange().getStartOffset());
        if (cabs.getStartOffset() != e || !text.contentEquals(cabs.subSequence(copy.expansion.text))) continue;
        if (first == null) first = c;
        // resolve() first: the multiResolve of a function reference is not the same answer
        PsiElement single = c.resolve();
        if (single != null) {
          PsiElement real = ErlangMacroLayer.exit(copy.toReal(single), file);
          if (real != null) targets.add(real);
        }
        else if (c instanceof PsiPolyVariantReference p) {
          for (ResolveResult r : p.multiResolve(false)) {
            PsiElement real = ErlangMacroLayer.exit(copy.toReal(r.getElement()), file);
            if (real != null) targets.add(real);
          }
        }
      }
    }
    if (first == null) return null;
    return new Answer(first, PsiElementResolveResult.createResults(targets));
  }

  /**
   * "name/arity" when the copy's reference at the token is a local function reference that resolves to nothing (erlc
   * reports {@code function name/arity undefined}); null otherwise, also when the copy is not there.
   */
  public static @Nullable String unresolvedFunctionAt(@NotNull PsiElement leaf) {
    if (!ErlangMacroLayer.isEnabled()) return null;
    PsiElement host = leaf.getParent() instanceof ErlangAtom atom ? atom : leaf.getParent();
    if (host == null) return null;
    boolean candidate = false;
    for (PsiReference r : find(host)) if (r instanceof ErlangMacroLayerTokenReference t && t.myLeaf == leaf) candidate = true;
    if (!candidate) return null;
    if (mainTreeResolves(host)) return null;
    Answer a = answer(leaf, "token-inspection");
    if (a == null || a.results.length > 0) return null;
    PsiReference c = a.copyReference;
    if (!(c instanceof ErlangFunctionReference fr)) return null;
    PsiElement e = c.getElement();
    // only a local call that the expansion makes of the token (not the reference of a provider, not m:f())
    if (!(e instanceof ErlangFunctionCallExpression) || e.getParent() instanceof ErlangGlobalFunctionCallExpression) return null;
    if (fr.getArity() < 0 || c.resolve() != null) return null;
    return fr.getName() + "/" + fr.getArity();
  }
}
