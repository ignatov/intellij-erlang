package org.intellij.erlang.macrolayer;

import com.intellij.codeInsight.CodeInsightSettings;
import com.intellij.codeInsight.completion.*;
import com.intellij.ide.plugins.PluginManagerCore;
import com.intellij.openapi.extensions.LoadingOrder;
import com.intellij.openapi.extensions.PluginId;
import com.intellij.psi.PsiFile;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * #1910: the functions that macros make reach the lookup with the file's own functions, not only after every other
 * contributor (the exports of the modules that match the prefix, for example) has delivered its items: the shown lookup keeps the
 * items that came first, so a made function that arrives last appears below them. A contributor registered before the
 * layer's one records the order in which the items reach the lookup.
 */
public class ErlangMacroLayerMadeNameOrderTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  static final List<String> ARRIVED = Collections.synchronizedList(new ArrayList<>());
  private boolean myAutocomplete;

  public static class Recorder extends CompletionContributor {
    @Override
    public void fillCompletionVariants(@NotNull CompletionParameters parameters, @NotNull CompletionResultSet result) {
      result.runRemainingContributors(parameters, r -> {
        ARRIVED.add(r.getLookupElement().getLookupString());
        result.passResult(r);
      });
    }
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
    myAutocomplete = CodeInsightSettings.getInstance().AUTOCOMPLETE_ON_CODE_COMPLETION;
    CodeInsightSettings.getInstance().AUTOCOMPLETE_ON_CODE_COMPLETION = false;
    CompletionContributorEP ep = new CompletionContributorEP("Erlang", Recorder.class.getName(),
                                                             PluginManagerCore.getPlugin(PluginId.getId("org.jetbrains.erlang")));
    CompletionContributor.EP.getPoint().registerExtension(ep, LoadingOrder.readOrder("first, before ErlangMacroLayerCompletion"),
                                                          getTestRootDisposable());
    ARRIVED.clear();
  }

  @Override
  protected void tearDown() throws Exception {
    try {
      CodeInsightSettings.getInstance().AUTOCOMPLETE_ON_CODE_COMPLETION = myAutocomplete;
    }
    finally {
      super.tearDown();
    }
  }

  /** small_order/0 arrives with small_fn/0, before the exports of smart_cart that the same provider adds after the local functions. */
  public void testFunctionMadeByMacroArrivesWithTheLocalFunctions() {
    myFixture.addFileToProject("smart_cart.erl", "-module(smart_cart).\n-export([start/0]).\nstart() -> ok.\n");
    String text = "-module(shop_tests).\n-export([all/0, small_order/0, small_fn/0]).\n\n" +
                  "-define(TEST(Name, Expr), Name() -> Expr).\n\n" +
                  "?TEST(small_order, ok).\n\nsmall_fn() -> ok.\n\n" +
                  "all() ->\n  small_fn(),\n  sma<caret>.\n";
    PsiFile f = myFixture.addFileToProject("shop_tests.erl", text.replace("<caret>", ""));
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    myFixture.doHighlighting();
    myFixture.getEditor().getCaretModel().moveToOffset(text.indexOf("<caret>"));
    myFixture.complete(CompletionType.BASIC);
    List<String> shown = myFixture.getLookupElementStrings();
    List<String> arrived = new ArrayList<>(ARRIVED);
    assertNotNull(shown);
    assertTrue(shown.toString(), shown.containsAll(List.of("small_fn", "small_order", "smart_cart")));
    assertTrue("arrival order " + arrived, arrived.contains("small_order") && arrived.contains("smart_cart:start"));
    assertTrue("small_order/0 arrives before smart_cart:start/0, arrival order " + arrived,
               arrived.indexOf("small_order") < arrived.indexOf("smart_cart:start"));
  }
}
