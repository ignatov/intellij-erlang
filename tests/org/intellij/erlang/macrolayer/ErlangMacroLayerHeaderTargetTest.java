package org.intellij.erlang.macrolayer;

import com.intellij.openapi.application.WriteAction;
import com.intellij.openapi.fileEditor.FileEditorManager;
import com.intellij.openapi.util.TextRange;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiFileFactory;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.util.IncorrectOperationException;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.ErlangLanguage;
import org.intellij.erlang.parser.macro.ErlangMacroExpander;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

/** The resolve target in the body of a header macro: its answers when the header changes, navigation and its kinds. */
public class ErlangMacroLayerHeaderTargetTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final String HEADER = "-define(H_X, Xh = 1).\n";

  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return LayerTestSupport.descriptor();
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    setUpProjectSdk();
  }

  /** The index of the token {@code text} in the first directive of the header. */
  private static int indexOf(PsiFile header, String text) {
    ErlangMacroExpander.HeaderSummary s = ErlangMacroLayer.summaryOf(header);
    var toks = s.directives.get(0).tokens;
    for (int i = 0; i < toks.size(); i++) {
      if (toks.get(i).text().equals(text)) return i;
    }
    throw new AssertionError(text + " is not a token of " + header.getText());
  }

  private ErlangMacroLayerHeaderTarget target(VirtualFile header, int directive, int index, String text) {
    return new ErlangMacroLayerHeaderTarget(getProject(), header, directive, index, text, ErlangQVar.class, "variable");
  }

  private ErlangMacroLayerHeaderTarget xh(PsiFile header) {
    return target(header.getVirtualFile(), 0, indexOf(header, "Xh"), "Xh");
  }

  public void testNameTextAndLength() {
    PsiFile h = myFixture.addFileToProject("n/h.hrl", HEADER);
    ErlangMacroLayerHeaderTarget t = xh(h);
    assertEquals("Xh", t.getName());
    assertEquals("Xh", t.getText());
    assertEquals(2, t.getTextLength());
    assertEquals(HEADER.indexOf("Xh"), t.getTextOffset());
    assertEquals(TextRange.from(HEADER.indexOf("Xh"), 2), t.getTextRange());
    assertSame(h, t.getContainingFile());
    assertSame(h, t.getParent());
    assertTrue(t.isPhysical());
    assertTrue(t.isValid());
    assertSame(ErlangLanguage.INSTANCE, t.getLanguage());
    assertSame(getProject(), t.getProject());
    assertEquals("variable", t.getKind());
    assertEquals("Xh", t.getPresentableText());
    assertEquals("h.hrl", t.getLocationString());
    assertEquals(xh(h).hashCode(), t.hashCode());
    assertEquals("HeaderTarget(h.hrl#0:" + indexOf(h, "Xh") + " Xh)", t.toString());
  }

  public void testRenameIsRefused() {
    PsiFile h = myFixture.addFileToProject("r/h.hrl", HEADER);
    ErlangMacroLayerHeaderTarget t = xh(h);
    try {
      t.setName("Yh");
      fail("a name in the body of a header macro was renamed");
    }
    catch (IncorrectOperationException e) {
      assertEquals("A name in the body of a header macro is not renamed from an includer", e.getMessage());
    }
    assertEquals(HEADER, h.getText());
  }

  public void testNoDirectiveOrTokenAtThePlace() {
    PsiFile h = myFixture.addFileToProject("d/h.hrl", HEADER);
    int index = indexOf(h, "Xh");
    // no such directive
    ErlangMacroLayerHeaderTarget noDirective = target(h.getVirtualFile(), 1, index, "Xh");
    assertNull(noDirective.currentRange());
    assertFalse(noDirective.isValid());
    assertFalse(noDirective.canNavigate());
    assertEquals(0, noDirective.getTextOffset());
    // the directive has fewer tokens
    ErlangMacroLayerHeaderTarget noToken = target(h.getVirtualFile(), 0, 1000, "Xh");
    assertNull(noToken.currentRange());
    assertFalse(noToken.isValid());
    // the token has another text
    ErlangMacroLayerHeaderTarget otherText = target(h.getVirtualFile(), 0, index, "Yh");
    assertNull(otherText.currentRange());
    assertNull(otherText.getTextRange());
    // without a range, navigation goes to the header file
    assertSame(h, otherText.getNavigationElement());
  }

  public void testNavigationElementIsTheVariableOfTheHeader() {
    PsiFile h = myFixture.addFileToProject("e/h.hrl", HEADER);
    PsiElement e = xh(h).getNavigationElement();
    assertInstanceOf(e, ErlangQVar.class);
    assertSame(h, e.getContainingFile());
    assertEquals("Xh", e.getText());
    assertEquals(HEADER.indexOf("Xh"), e.getTextOffset());
  }

  public void testNavigateOpensTheHeaderAtTheName() {
    PsiFile h = myFixture.addFileToProject("g/h.hrl", HEADER);
    myFixture.configureByText("a.erl", "-module(a).\n");
    xh(h).navigate(true);
    FileEditorManager editors = FileEditorManager.getInstance(getProject());
    assertSame(h.getVirtualFile(), editors.getSelectedTextEditor().getVirtualFile());
    assertEquals(HEADER.indexOf("Xh"), editors.getSelectedTextEditor().getCaretModel().getOffset());
  }

  public void testDeletedHeader() throws Exception {
    PsiFile h = myFixture.addFileToProject("x/h.hrl", HEADER);
    ErlangMacroLayerHeaderTarget t = xh(h);
    VirtualFile vf = h.getVirtualFile();
    WriteAction.run(() -> vf.delete(this));
    assertFalse(t.isValid());
    assertNull(t.currentRange());
    assertNull(t.getContainingFile());
    assertNull(t.getParent());
    assertFalse(t.isPhysical());
    assertEquals(0, t.getTextOffset());
    // nothing to navigate to: the target stands for itself
    assertSame(t, t.getNavigationElement());
    assertEquals("h.hrl", t.getLocationString());
  }

  public void testHeaderThatIsNotAPhysicalFile() {
    PsiFile h = PsiFileFactory.getInstance(getProject()).createFileFromText("h.hrl", ErlangFileType.HEADER, HEADER, 0, false);
    VirtualFile vf = h.getViewProvider().getVirtualFile();
    assertFalse(h.isPhysical());
    assertSame(h, getPsiManager().findFile(vf));
    ErlangMacroLayerHeaderTarget t = target(vf, 0, indexOf(h, "Xh"), "Xh");
    assertNotNull(t.getContainingFile());
    assertFalse(t.isPhysical());
  }

  public void testEquivalence() {
    PsiFile h = myFixture.addFileToProject("q/h.hrl", HEADER);
    PsiFile h2 = myFixture.addFileToProject("q/h2.hrl", HEADER);
    ErlangMacroLayerHeaderTarget t = xh(h);
    PsiElement real = t.getNavigationElement();
    assertTrue(t.isEquivalentTo(t));
    assertTrue(t.isEquivalentTo(xh(h)));
    assertTrue(t.isEquivalentTo(real));
    assertFalse(t.isEquivalentTo(null));
    // another target, also of the same name in another header
    assertFalse(t.isEquivalentTo(xh(h2)));
    // an element without a file
    assertFalse(t.isEquivalentTo(getPsiManager().findDirectory(h.getVirtualFile().getParent())));
    // the same range in another header
    assertFalse(t.isEquivalentTo(xh(h2).getNavigationElement()));
    // another range in the same header
    assertFalse(t.isEquivalentTo(PsiTreeUtil.findChildOfType(h, ErlangMacrosName.class)));
    // the target no longer has a range
    ErlangMacroLayerHeaderTarget gone = target(h.getVirtualFile(), 0, indexOf(h, "Xh"), "Yh");
    assertFalse(gone.isEquivalentTo(real));
    // the same header, another directive or another token
    ErlangMacroLayerHeaderTarget otherDirective = target(h.getVirtualFile(), 1, indexOf(h, "Xh"), "Xh");
    ErlangMacroLayerHeaderTarget otherToken = target(h.getVirtualFile(), 0, indexOf(h, "H_X"), "H_X");
    assertFalse(t.equals(otherDirective));
    assertFalse(t.equals(otherToken));
    assertFalse(t.isEquivalentTo(otherDirective));
    assertFalse(t.isEquivalentTo(otherToken));
  }

  public void testKindOf() {
    PsiFile f = myFixture.configureByText("k.erl", """
      -module(k).
      -define(M, 1).
      -record(r, {a :: integer()}).
      -type t() :: atom().
      f(V) -> {V, ok, 1}.
      """);
    assertEquals("variable", ErlangMacroLayerHeaderTarget.kindOf(PsiTreeUtil.findChildOfType(f, ErlangQVar.class)));
    assertEquals("function", ErlangMacroLayerHeaderTarget.kindOf(PsiTreeUtil.findChildOfType(f, ErlangFunction.class)));
    assertEquals("record", ErlangMacroLayerHeaderTarget.kindOf(PsiTreeUtil.findChildOfType(f, ErlangRecordDefinition.class)));
    assertEquals("record field", ErlangMacroLayerHeaderTarget.kindOf(PsiTreeUtil.findChildOfType(f, ErlangTypedExpr.class)));
    assertEquals("type", ErlangMacroLayerHeaderTarget.kindOf(PsiTreeUtil.findChildOfType(f, ErlangTypeDefinition.class)));
    assertEquals("macro", ErlangMacroLayerHeaderTarget.kindOf(PsiTreeUtil.findChildOfType(f, ErlangMacrosDefinition.class)));
    ErlangFunction function = PsiTreeUtil.findChildOfType(f, ErlangFunction.class);
    ErlangQAtom ok = PsiTreeUtil.findChildOfType(function.getFunctionClauseList().get(0).getClauseBody(), ErlangQAtom.class);
    assertEquals("ok", ok.getText());
    assertEquals("atom", ErlangMacroLayerHeaderTarget.kindOf(ok));
    assertEquals("name", ErlangMacroLayerHeaderTarget.kindOf(f));
  }
}
