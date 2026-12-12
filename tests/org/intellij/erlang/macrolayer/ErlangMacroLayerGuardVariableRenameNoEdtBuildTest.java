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
 * #2105: in {@code ?match(Mem when integer(Mem), ...)} the second {@code Mem} is bound by the first one in the
 * expansion (erlc: renaming only one of them leaves the other unbound). The rename of the second {@code Mem} renames
 * both, with the default setting that the layer never builds on the UI thread (as in the robustness sweep). It is not
 * refused as a rename that "started before the macro expansion was ready".
 */
public class ErlangMacroLayerGuardVariableRenameNoEdtBuildTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  public ErlangMacroLayerGuardVariableRenameNoEdtBuildTest() {
    this(false);
  }

  protected ErlangMacroLayerGuardVariableRenameNoEdtBuildTest(boolean isSmallIde) {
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
    ErlangMacroLayer.setEdtBuildForTests(false, getTestRootDisposable());
  }

  /** Right after the file is opened, before anything built its copy: the sweep renames without highlighting first. */
  public void testRenameOfVariableBoundByMacroArgumentRightAfterOpening() throws Exception {
    String text = read(Paths.get("testData/macroLayer/issue2105/oldGuard.erl"));
    PsiFile file = myFixture.configureByText("oldGuard.erl", text);
    int at = text.indexOf("integer(Mem)") + "integer(".length();
    ErlangQVar use = PsiTreeUtil.getParentOfType(file.findElementAt(at), ErlangQVar.class, false);
    assertNotNull(use);
    myFixture.renameElement(use, "SweepRenamed");
    PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
    assertEquals(text.replace("?match(Mem when integer(Mem),", "?match(SweepRenamed when integer(SweepRenamed),"),
                 myFixture.getFile().getText());
  }

  /** The same name in two uses of the macro, right after opening: only the renamed use and its own binding change. */
  public void testRenameOfVariableBoundByOneOfTwoMacroUsesRightAfterOpening() throws Exception {
    String text = read(Paths.get("testData/macroLayer/issue2060/twoUses.erl"));
    PsiFile file = myFixture.configureByText("twoUses.erl", text);
    int second = text.lastIndexOf("?match(I when is_integer(I)");
    int at = text.indexOf("is_integer(I)", second) + "is_integer(".length();
    ErlangQVar use = PsiTreeUtil.getParentOfType(file.findElementAt(at), ErlangQVar.class, false);
    assertNotNull(use);
    myFixture.renameElement(use, "SweepRenamed");
    PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
    assertEquals(text.substring(0, second) +
                 text.substring(second).replace("?match(I when is_integer(I),", "?match(SweepRenamed when is_integer(SweepRenamed),"),
                 myFixture.getFile().getText());
  }
}
