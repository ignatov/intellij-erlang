package org.intellij.erlang.macrolayer;

import com.intellij.psi.PsiDocumentManager;
import com.intellij.psi.PsiFile;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.testFramework.LightProjectDescriptor;
import org.intellij.erlang.psi.ErlangQVar;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.nio.file.Paths;

import static org.intellij.erlang.macrolayer.LayerTestSupport.*;

/**
 * #2146: in {@code ?M(A + 1)} the {@code A} of the argument is bound by {@code A = 1} in the body of the macro
 * (erlc: renaming only the use leaves it unbound). Renaming the use renames the binding in the body too; it is not
 * refused as a rename that "started before the macro expansion was ready", which a retry would give again.
 */
public class ErlangMacroLayerCapturedArgumentVariableRenameTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  public ErlangMacroLayerCapturedArgumentVariableRenameTest() {
    this(false);
  }

  protected ErlangMacroLayerCapturedArgumentVariableRenameTest(boolean isSmallIde) {
    super(isSmallIde);
  }

  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return descriptor();
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    setUpProjectSdk();
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
  }

  private void doTest(boolean highlightFirst) throws Exception {
    String text = read(Paths.get("testData/macroLayer/issue2146/captured.erl"));
    PsiFile file = myFixture.configureByText("captured.erl", text);
    if (highlightFirst) myFixture.doHighlighting();
    int at = text.indexOf("?M(A + 1)") + "?M(".length();
    ErlangQVar use = PsiTreeUtil.getParentOfType(file.findElementAt(at), ErlangQVar.class, false);
    assertNotNull(use);
    myFixture.renameElement(use, "SweepRenamed");
    PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
    assertEquals(text.replace("A = 1", "SweepRenamed = 1").replace("?M(A + 1)", "?M(SweepRenamed + 1)"),
                 myFixture.getFile().getText());
  }

  /** As the robustness sweep renames: right after opening, with the default setting that the layer never builds on the UI thread. */
  public void testRenameOfArgumentVariableBoundInMacroBodyRightAfterOpening() throws Exception {
    ErlangMacroLayer.setEdtBuildForTests(false, getTestRootDisposable());
    doTest(false);
  }

  /** With the copy of the file built by highlighting, as in the IDE after the file was opened. */
  public void testRenameOfArgumentVariableBoundInMacroBodyAfterHighlighting() throws Exception {
    ErlangMacroLayer.setEdtBuildForTests(true, getTestRootDisposable());
    doTest(true);
  }
}
