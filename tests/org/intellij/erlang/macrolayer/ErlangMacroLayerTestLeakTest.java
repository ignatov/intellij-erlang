package org.intellij.erlang.macrolayer;

import com.intellij.psi.PsiElement;
import junit.framework.TestCase;

import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.Map;

/**
 * The JUnit vintage engine keeps every test instance alive until the run ends, so a macro-layer test that still holds
 * a {@link PsiElement} after its tearDown keeps its disposed light project alive, and a later test fails the
 * project leak check of the platform ("Too many projects leaked", #2009).
 */
public class ErlangMacroLayerTestLeakTest extends TestCase {
  public void testMultiResolveTestHoldsNoPsiAfterTearDown() throws Throwable {
    assertHoldsNoPsiAfterRun(new ErlangMacroLayerMultiResolveTest(), "testCallOfAFunctionMadeByASameFileMacro");
  }

  public void testTokenReferenceTestHoldsNoPsiAfterTearDown() throws Throwable {
    assertHoldsNoPsiAfterRun(new ErlangMacroLayerTokenReferenceTest(), "testRenameBareAtomToNameThatNeedsQuotes");
  }

  public void testRenameTestHoldsNoPsiAfterTearDown() throws Throwable {
    assertHoldsNoPsiAfterRun(new ErlangMacroLayerRenameTest(), "testFunctionNamedInSameFileMacroBody");
  }

  public void testRename6TestHoldsNoPsiAfterTearDown() throws Throwable {
    assertHoldsNoPsiAfterRun(new ErlangMacroLayerRename6Test(), "testInplaceRenameOfASameFileBodyVariable");
  }

  public void testActiveCallersTestHoldsNoPsiAfterTearDown() throws Throwable {
    assertHoldsNoPsiAfterRun(new ErlangMacroLayerActiveCallersTest(), "testReferenceSearchFromAPooledThreadRightAfterTyping");
  }

  public void testRenameAfterTypingTestHoldsNoPsiAfterTearDown() throws Throwable {
    assertHoldsNoPsiAfterRun(new ErlangMacroLayerRenameAfterTypingTest(), "testRenameOfAHeaderBodyVariableRightAfterTyping");
  }

  public void testNoIndicatorTestHoldsNoPsiAfterTearDown() throws Throwable {
    assertHoldsNoPsiAfterRun(new ErlangMacroLayerNoIndicatorTest(),
                             "testTargetAndRenameOfAFunctionMadeByAHeaderMacroWithoutAnIndicatorRightAfterTyping");
  }

  public void testMacroUseTestHoldsNoPsiAfterTearDown() throws Throwable {
    assertHoldsNoPsiAfterRun(new ErlangMacroUseTest(), "testOwnerGoToDeclaration");
  }

  public void testNavigationTestHoldsNoPsiAfterTearDown() throws Throwable {
    assertHoldsNoPsiAfterRun(new ErlangMacroLayerNavigationTest(), "testRecordMadeByMacro");
  }

  private static void assertHoldsNoPsiAfterRun(TestCase test, String name) throws Throwable {
    test.setName(name);
    test.runBare();
    List<String> held = new ArrayList<>();
    for (Field f : test.getClass().getDeclaredFields()) {
      if (Modifier.isStatic(f.getModifiers()) || f.getType().isPrimitive()) continue;
      f.setAccessible(true);
      Object value = f.get(test);
      if (holdsPsi(value)) held.add(f.getName() + " = " + value);
    }
    assertEquals(test.getClass().getSimpleName() + "." + name + " keeps PSI of its disposed project",
                 "[]", held.toString());
  }

  private static boolean holdsPsi(Object value) {
    if (value instanceof PsiElement) return true;
    if (value instanceof Map<?, ?> map) return holdsPsi(map.keySet()) || holdsPsi(map.values());
    if (value instanceof Collection<?> c) {
      for (Object o : c) {
        if (holdsPsi(o)) return true;
      }
    }
    return false;
  }
}
