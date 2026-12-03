package org.intellij.erlang.macrolayer;

import com.intellij.openapi.Disposable;
import com.intellij.openapi.util.Disposer;
import com.intellij.psi.*;
import com.intellij.psi.impl.DebugUtil;
import com.intellij.psi.search.searches.ReferencesSearch;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.util.IdempotenceChecker;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangRecordDefinition;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.*;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.intellij.erlang.macrolayer.LayerTestSupport.descriptor;
import static org.intellij.erlang.macrolayer.LayerTestSupport.inBackgroundWithIndicator;

public class TmpProbeTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected LightProjectDescriptor getProjectDescriptor() { return descriptor(); }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    setUpProjectSdk();
    ErlangMacroLayer.setModeForTests(ErlangMacroLayer.Mode.LAYER, getTestRootDisposable());
  }

  private static String module(String name, int uses) {
    StringBuilder sb = new StringBuilder("-module(" + name + ").\n-export([t/0]).\n-record(r, {a}).\n-define(PAR, ()).\nfoo() -> ok.\nt() ->\n  foo?PAR,\n  [");
    for (int i = 0; i < uses; i++) sb.append(i == 0 ? "" : ",\n   ").append("#r{}");
    return sb.append("].\n").toString();
  }

  public void testDump() throws Exception {
    PsiFile f = myFixture.addFileToProject("h/d.erl", module("d", 3));
    System.err.println(DebugUtil.psiToString(f, true, false));
    PsiFile g = myFixture.addFileToProject("h/e.erl", module("e", 20000));
    int n = 0;
    for (PsiElement c = g.getFirstChild(); c != null; c = c.getNextSibling()) n++;
    System.err.println("TOP CHILDREN " + n);
  }

  public void testProfile() throws Exception {
    IdempotenceChecker.disableRandomChecksUntil(getTestRootDisposable());
    PsiFile f = myFixture.addFileToProject("h/c10t.erl", module("c10t", 20_000));
    myFixture.configureFromExistingVirtualFile(f.getVirtualFile());
    for (int i = 0; i < 5; i++) { search(f, ErlangMacroLayer.Mode.LAYER); search(f, ErlangMacroLayer.Mode.OFF); }
    Map<String, Integer> counts = new ConcurrentHashMap<>();
    AtomicBoolean stop = new AtomicBoolean();
    Thread sampler = new Thread(() -> {
      while (!stop.get()) {
        for (Map.Entry<Thread, StackTraceElement[]> e : Thread.getAllStackTraces().entrySet()) {
          StackTraceElement[] st = e.getValue();
          boolean in = false;
          for (StackTraceElement s : st) if (s.getClassName().contains("ReferencesSearch") || s.getClassName().contains("PsiSearchHelperImpl")) in = true;
          if (!in || e.getKey() == Thread.currentThread()) continue;
          StringBuilder sb = new StringBuilder();
          int k = 0;
          for (StackTraceElement s : st) {
            if (k++ > 14) break;
            sb.append(s.getClassName().replaceAll(".*\\.", "")).append('.').append(s.getMethodName()).append(':').append(s.getLineNumber()).append(" < ");
          }
          counts.merge(sb.toString(), 1, Integer::sum);
        }
        try { Thread.sleep(1); } catch (InterruptedException ignored) {}
      }
    });
    sampler.start();
    long t0 = System.nanoTime();
    for (int i = 0; i < 40; i++) search(f, ErlangMacroLayer.Mode.LAYER);
    System.err.println("LAYER ms per search " + (System.nanoTime() - t0) / 40_000_000);
    stop.set(true);
    sampler.join();
    counts.entrySet().stream().sorted((a, b) -> b.getValue() - a.getValue()).limit(40).forEach(e -> System.err.println(e.getValue() + "  " + e.getKey()));
  }

  private int search(PsiFile f, ErlangMacroLayer.Mode mode) throws Exception {
    Disposable d = Disposer.newDisposable();
    try {
      ErlangMacroLayer.setModeForTests(mode, d);
      PsiManager.getInstance(getProject()).dropPsiCaches();
      ErlangRecordDefinition rec = inBackgroundWithIndicator(() -> ((ErlangFile)f).getRecord("r"));
      return inBackgroundWithIndicator(() -> ReferencesSearch.search(rec).findAll().size());
    }
    finally { Disposer.dispose(d); }
  }
}
