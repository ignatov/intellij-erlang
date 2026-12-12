package org.intellij.erlang.psi.impl;

import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.SyntaxTraverser;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.List;

public class ErlangCompositeElementImplTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  // issue 2039: 1 + 1 + ... + 1 is as deep as it is long; asking each of its elements for the project climbed every ancestor
  public void testProjectOfDeepChainElementsScalesLinearly() {
    projectOfEveryElement(1000);
    long small = projectOfEveryElement(2000);
    long large = projectOfEveryElement(8000);
    assertTrue("asking 4x as many elements took " + small + " ms and " + large + " ms (" + large / Math.max(1, small) + "x)",
               large < 8 * Math.max(small, 100));
  }

  private long projectOfEveryElement(int n) {
    PsiFile file = myFixture.configureByText("deep_chain.erl", "f() -> 1" + " + 1".repeat(n) + ".\n");
    List<ErlangCompositeElementImpl> elements = SyntaxTraverser.psiTraverser(file).filter(ErlangCompositeElementImpl.class).toList();
    assertTrue(elements.size() > n);
    long start = System.nanoTime();
    for (PsiElement element : elements) {
      assertSame(getProject(), element.getProject());
    }
    return (System.nanoTime() - start) / 1_000_000;
  }
}
