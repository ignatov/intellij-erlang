package org.intellij.erlang.refactoring.introduce;

import com.intellij.openapi.ui.ValidationInfo;
import com.intellij.openapi.util.Disposer;
import com.intellij.psi.util.PsiTreeUtil;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangNamedElement;
import org.intellij.erlang.psi.ErlangQVar;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.Collections;
import java.util.List;

public class ErlangExtractFunctionDialogTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  public void testNameTakenWithSameArityIsRejected() {
    ValidationInfo info = validate("compute", 1);
    assertNotNull(info);
    assertEquals("Function compute/1 already exists", info.message);
  }

  public void testNameTakenWithOtherArityIsAccepted() {
    assertNull(validate("compute", 0));
  }

  public void testFreeNameIsAccepted() {
    assertNull(validate("compute1", 1));
  }

  private ValidationInfo validate(String name, int arity) {
    myFixture.configureByText("dialog.erl", "run(X) -> compute(X).\n\ncompute(X) -> X * 2.\n");
    ErlangFile file = (ErlangFile) myFixture.getFile();
    List<ErlangNamedElement> inParams = arity == 0
                                        ? Collections.emptyList()
                                        : Collections.singletonList(PsiTreeUtil.findChildOfType(file, ErlangQVar.class));
    ErlangExtractFunctionDialog dialog = new ErlangExtractFunctionDialog(getProject(), name, inParams, file);
    try {
      return dialog.doValidate();
    }
    finally {
      Disposer.dispose(dialog.getDisposable());
    }
  }
}
