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
 * #2060: in {@code ?match(I when is_integer(I), ...)} the second {@code I} is bound by the first one in the expansion
 * (erlc: renaming only one of them leaves the other unbound). With the macro layer built, renaming the second
 * {@code I} renames both; it is not refused as a rename that "started before the macro expansion was ready".
 */
public class ErlangMacroLayerGuardVariableRenameTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return descriptor();
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    setUpProjectSdk();
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    ErlangMacroLayer.setEdtBuildForTests(true, getTestRootDisposable());
  }

  public void testRenameOfVariableBoundByMacroArgument() throws Exception {
    String text = read(Paths.get("testData/macroLayer/issue2060/guard.erl"));
    PsiFile file = myFixture.configureByText("guard.erl", text);
    myFixture.doHighlighting();
    int at = text.indexOf("is_integer(I)") + "is_integer(".length();
    ErlangQVar use = PsiTreeUtil.getParentOfType(file.findElementAt(at), ErlangQVar.class, false);
    assertNotNull(use);
    myFixture.renameElement(use, "SweepRenamed");
    PsiDocumentManager.getInstance(getProject()).commitAllDocuments();
    assertEquals(text.replace("?match(I when is_integer(I),", "?match(SweepRenamed when is_integer(SweepRenamed),"),
                 myFixture.getFile().getText());
  }

  /** The same name in two uses of the macro in one function: each use has its own binding, only the renamed one changes. */
  public void testRenameOfVariableBoundByOneOfTwoMacroUses() throws Exception {
    String text = read(Paths.get("testData/macroLayer/issue2060/twoUses.erl"));
    PsiFile file = myFixture.configureByText("twoUses.erl", text);
    myFixture.doHighlighting();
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
