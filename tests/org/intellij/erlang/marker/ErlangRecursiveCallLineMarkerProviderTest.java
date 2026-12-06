package org.intellij.erlang.marker;

import com.intellij.codeInsight.daemon.GutterMark;
import com.intellij.codeInsight.daemon.LineMarkerInfo;
import com.intellij.openapi.editor.Document;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.ArrayList;
import java.util.List;

public class ErlangRecursiveCallLineMarkerProviderTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  /** #2039: the provider looks the document up once; recursive calls still get one icon per line, fun f/1 included. */
  public void testOneMarkerPerLineOfRecursiveCalls() {
    myFixture.configureByText("rec.erl", """
      -module(rec).
      -export([f/1, g/0]).
      f(0) -> 0;
      f(N) -> f(N - 1) + f(N - 2).
      g() ->
        F = fun g/0,
        h(F).
      h(X) -> X.
      """);
    assertEquals(List.of("4: Function f", "6: Function g"), recursiveCallMarkers());
  }

  private List<String> recursiveCallMarkers() {
    Document document = myFixture.getEditor().getDocument();
    List<String> marked = new ArrayList<>();
    for (GutterMark mark : myFixture.findAllGutters()) {
      if (mark instanceof LineMarkerInfo.LineMarkerGutterIconRenderer<?> r && "Recursive call".equals(mark.getTooltipText())) {
        marked.add((document.getLineNumber(r.getLineMarkerInfo().startOffset) + 1) + ": " + r.getAccessibleName());
      }
    }
    return marked;
  }
}
