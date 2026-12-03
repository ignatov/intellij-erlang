package org.intellij.erlang.macrolayer;

import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.util.Computable;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.io.IOException;
import java.io.InputStream;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;
import java.util.logging.Handler;
import java.util.logging.Level;
import java.util.logging.LogRecord;

/**
 * The build log itself: the event line, the switch read from the system property, the log file, idea.log and the
 * stats file. The switch is read once, when the class is initialized, so the tests that need it set load a fresh copy
 * of the class in its own class loader.
 */
public class ErlangMacroLayerLogTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final String PROPERTY = "erlang.macro.layer.log";
  private static final String LOG_CLASS = ErlangMacroLayerLog.class.getName();

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    ErlangMacroLayerLog.enableForTests(true);
    ErlangMacroLayerLog.reset();
  }

  @Override
  protected void tearDown() throws Exception {
    try {
      ErlangMacroLayerLog.reset();
      ErlangMacroLayerLog.enableForTests(false);
    }
    catch (Throwable e) {
      addSuppressedException(e);
    }
    finally {
      super.tearDown();
    }
  }

  public void testEventLine() {
    ErlangMacroLayerLog.Event ui = new ErlangMacroLayerLog.Event("BUILD", "a.erl", "main", true, 2_500_000, 3, 4, "miss",
                                                                "typing", "A.b < C.d", 1000, "k=v");
    assertEquals("BUILD\ta.erl\tmain\tedt\t2.500\t3\t4\tmiss\ttyping\tA.b < C.d\t1000\t997.5\tk=v", ui.line());
    ErlangMacroLayerLog.Event background = new ErlangMacroLayerLog.Event("SUMMARY", "b.hrl", "pool", false, 1_000, 0, 0, "",
                                                                        "", "", 5, "");
    assertEquals("SUMMARY\tb.hrl\tpool\tbgt\t0.001\t0\t0\t\t\t\t5\t5.0\t", background.line());
    assertEquals("A.b < C.d", ui.stack());
    assertEquals("k=v", ui.details());
    assertEquals("", background.stack());
    assertEquals("", background.details());
  }

  public void testEventRejectsNullTexts() {
    for (int i = 0; i < 7; i++) {
      String[] texts = {"BUILD", "a.erl", "main", "miss", "typing", "stack", "details"};
      texts[i] = null;
      try {
        new ErlangMacroLayerLog.Event(texts[0], texts[1], texts[2], false, 0, 0, 0, texts[3], texts[4], texts[5], 0, texts[6]);
        fail("no exception for a null text at position " + i);
      }
      catch (IllegalArgumentException expected) {
        // the @NotNull check of the record's constructor
      }
    }
  }

  public void testQueriesAndQueryTimeAreCountedWhileEnabled() {
    ErlangMacroLayerLog.query("macro", "a.erl");
    ErlangMacroLayerLog.query("macro", "a.erl");
    ErlangMacroLayerLog.query("record", "b.erl");
    ErlangMacroLayerLog.queryNanos(40);
    ErlangMacroLayerLog.queryNanos(2);
    assertEquals(Map.of("macro a.erl", 2, "record b.erl", 1), ErlangMacroLayerLog.queries());
    assertEquals(42, ErlangMacroLayerLog.queryNanosTotal());

    ErlangMacroLayerLog.enableForTests(false);
    ErlangMacroLayerLog.query("macro", "a.erl");
    ErlangMacroLayerLog.queryNanos(100);
    assertEquals(Map.of("macro a.erl", 2, "record b.erl", 1), ErlangMacroLayerLog.queries());
    assertEquals(42, ErlangMacroLayerLog.queryNanosTotal());

    ErlangMacroLayerLog.reset();
    assertEquals(Map.of(), ErlangMacroLayerLog.queries());
    assertEquals(0, ErlangMacroLayerLog.queryNanosTotal());
  }

  public void testEventIsKeptOnlyWhileEnabled() {
    ErlangMacroLayerLog.event("BUILD", "a.erl", 1_000_000, 10, 20, "miss", "typing");
    ErlangMacroLayerLog.enableForTests(false);
    ErlangMacroLayerLog.event("BUILD", "b.erl", 1_000_000, 10, 20, "miss", "typing");
    List<ErlangMacroLayerLog.Event> events = ErlangMacroLayerLog.events();
    assertEquals(1, events.size());
    ErlangMacroLayerLog.Event e = events.get(0);
    assertEquals("BUILD", e.kind());
    assertEquals("a.erl", e.file());
    assertEquals(1_000_000, e.nanos());
    assertEquals(10, e.sourceTokens());
    assertEquals(20, e.expandedTokens());
    assertEquals("miss", e.reason());
    assertEquals("typing", e.trigger());
    assertEquals("", e.details());
    assertEquals(Thread.currentThread().getName(), e.thread());
    assertEquals(ApplicationManager.getApplication().isDispatchThread(), e.edt());
    assertTrue(e.stack(), e.stack().contains("ErlangMacroLayerLogTest.testEventIsKeptOnlyWhileEnabled"));
  }

  public void testEventOnBackgroundThread() throws Exception {
    ApplicationManager.getApplication().executeOnPooledThread(
      () -> ErlangMacroLayerLog.event("CANCELLED", "a.erl", 5, 0, 0, "", "", "k=v")).get(10, TimeUnit.SECONDS);
    List<ErlangMacroLayerLog.Event> events = ErlangMacroLayerLog.events();
    assertEquals(1, events.size());
    ErlangMacroLayerLog.Event e = events.get(0);
    assertFalse(e.edt());
    assertEquals("k=v", e.details());
    assertFalse(e.thread(), e.thread().equals(Thread.currentThread().getName()));
    assertTrue(e.line(), e.line().startsWith("CANCELLED\ta.erl\t" + e.thread() + "\tbgt\t0.000\t"));
  }

  /** The stack summary skips the frames of computables, caching references and Kotlin, and keeps the first six others. */
  public void testStackSummarySkipsPlumbing() {
    new LogComputable().compute();
    new LogCachingReference().log();
    kotlin.LazyKt.lazy(() -> {
      ErlangMacroLayerLog.event("BUILD", "kotlin.erl", 0, 0, 0, "", "");
      return 1;
    }).getValue();
    List<ErlangMacroLayerLog.Event> events = ErlangMacroLayerLog.events();
    assertEquals(3, events.size());
    for (ErlangMacroLayerLog.Event e : events) {
      String stack = e.stack();
      assertFalse(stack, stack.contains("LogComputable"));
      assertFalse(stack, stack.contains("LogCachingReference"));
      assertFalse(stack, stack.contains("Lazy"));
      assertTrue(stack, stack.startsWith("ErlangMacroLayerLogTest."));
      assertTrue(stack, stack.contains("ErlangMacroLayerLogTest.testStackSummarySkipsPlumbing"));
      assertEquals(stack, 6, stack.split(" < ").length);
    }
  }

  public void testWriteStats() throws IOException {
    Path file = Files.createTempFile("macro-layer", ".stats.tsv");
    try {
      ErlangMacroLayerLog.writeStats(file);
      assertEquals(ErlangMacroLayerStats.summary(), Files.readString(file, StandardCharsets.UTF_8));
    }
    finally {
      Files.deleteIfExists(file);
    }
  }

  public void testWriteStatsToADirectoryLeavesItAlone() throws IOException {
    Path dir = Files.createTempDirectory("macro-layer");
    try {
      ErlangMacroLayerLog.writeStats(dir);
      assertTrue(Files.isDirectory(dir));
      try (var list = Files.list(dir)) {
        assertEquals(0, list.count());
      }
    }
    finally {
      Files.deleteIfExists(dir);
    }
  }

  public void testSwitchOff() throws Exception {
    assertFalse(isEnabled(loadWithSetting("off")));
    assertFalse(isEnabled(loadWithSetting(" OFF ")));
    assertFalse(isEnabled(loadWithSetting("   ")));
    String env = System.getenv("ERLANG_MACRO_LAYER_LOG");
    boolean envOn = env != null && !env.isBlank() && !"off".equalsIgnoreCase(env.trim());
    assertEquals(envOn, isEnabled(loadWithSetting("")));
    assertEquals(envOn, isEnabled(loadWithSetting(null)));
  }

  public void testSwitchOnWritesIdeaLog() throws Exception {
    Class<?> log = loadWithSetting(" On ");
    assertTrue(isEnabled(log));
    java.util.logging.Logger jul = java.util.logging.Logger.getLogger("#" + LOG_CLASS);
    List<String> messages = new ArrayList<>();
    Handler handler = new Handler() {
      @Override
      public void publish(LogRecord record) {
        messages.add(record.getMessage());
      }

      @Override
      public void flush() {
      }

      @Override
      public void close() {
      }
    };
    Level level = jul.getLevel();
    jul.setLevel(Level.INFO);
    jul.addHandler(handler);
    try {
      event(log, "SUMMARY", "on.hrl");
    }
    finally {
      jul.removeHandler(handler);
      jul.setLevel(level);
    }
    List<?> events = (List<?>)log.getMethod("events").invoke(null);
    assertEquals(1, events.size());
    String line = (String)events.get(0).getClass().getMethod("line").invoke(events.get(0));
    assertTrue(line, line.startsWith("SUMMARY\ton.hrl\t"));
    assertEquals(List.of("macro layer " + line), messages);
  }

  public void testSwitchToFileAppendsLines() throws Exception {
    Path dir = Files.createTempDirectory("macro-layer");
    Path file = dir.resolve("log.tsv");
    try {
      Class<?> log = loadWithSetting(" " + file + " ");
      assertTrue(isEnabled(log));
      event(log, "BUILD", "first.erl");
      event(log, "EDT_MISS", "second.erl");
      List<String> lines = Files.readAllLines(file, StandardCharsets.UTF_8);
      assertEquals(lines.toString(), 2, lines.size());
      assertTrue(lines.get(0), lines.get(0).startsWith("BUILD\tfirst.erl\t"));
      assertTrue(lines.get(1), lines.get(1).startsWith("EDT_MISS\tsecond.erl\t"));
      assertEquals(2, ((List<?>)log.getMethod("events").invoke(null)).size());

      // past the cap the event is no longer kept in memory, but it is still written
      Field count = log.getDeclaredField("EVENT_COUNT");
      count.setAccessible(true);
      Field max = log.getDeclaredField("MAX_KEPT");
      max.setAccessible(true);
      ((java.util.concurrent.atomic.AtomicInteger)count.get(null)).set(max.getInt(null));
      event(log, "BUILD", "third.erl");
      assertEquals(2, ((List<?>)log.getMethod("events").invoke(null)).size());
      lines = Files.readAllLines(file, StandardCharsets.UTF_8);
      assertEquals(lines.toString(), 3, lines.size());
      assertTrue(lines.get(2), lines.get(2).startsWith("BUILD\tthird.erl\t"));
    }
    finally {
      Files.deleteIfExists(file);
      Files.deleteIfExists(dir);
    }
  }

  public void testSwitchToUnwritableFileKeepsTheEvent() throws Exception {
    Path dir = Files.createTempDirectory("macro-layer");
    try {
      // the folder of the log file does not exist: the write fails and is only logged at debug level
      Class<?> log = loadWithSetting(dir.resolve("missing").resolve("log.tsv").toString());
      assertTrue(isEnabled(log));
      event(log, "BUILD", "missing.erl");
      List<?> events = (List<?>)log.getMethod("events").invoke(null);
      assertEquals(1, events.size());
      String line = (String)events.get(0).getClass().getMethod("line").invoke(events.get(0));
      assertTrue(line, line.startsWith("BUILD\tmissing.erl\t"));
      try (var list = Files.list(dir)) {
        assertEquals(0, list.count());
      }
    }
    finally {
      Files.deleteIfExists(dir);
    }
  }

  private static void event(Class<?> log, String kind, String file) throws Exception {
    Method event = log.getMethod("event", String.class, String.class, long.class, int.class, int.class, String.class, String.class);
    try {
      event.invoke(null, kind, file, 1_000L, 1, 2, "miss", "test");
    }
    catch (InvocationTargetException e) {
      throw (Exception)e.getCause();
    }
  }

  private static boolean isEnabled(Class<?> log) throws Exception {
    return (Boolean)log.getMethod("isEnabled").invoke(null);
  }

  /** A fresh copy of the log class, initialized while the system property holds {@code setting} ({@code null}: unset). */
  private static Class<?> loadWithSetting(String setting) throws Exception {
    String old = System.getProperty(PROPERTY);
    if (setting == null) System.clearProperty(PROPERTY);
    else System.setProperty(PROPERTY, setting);
    try {
      ClassLoader parent = ErlangMacroLayerLog.class.getClassLoader();
      ClassLoader isolated = new ClassLoader(parent) {
        @Override
        protected Class<?> loadClass(String name, boolean resolve) throws ClassNotFoundException {
          if (!name.equals(LOG_CLASS) && !name.startsWith(LOG_CLASS + "$")) return super.loadClass(name, resolve);
          synchronized (getClassLoadingLock(name)) {
            Class<?> c = findLoadedClass(name);
            if (c != null) return c;
            try (InputStream in = parent.getResourceAsStream(name.replace('.', '/') + ".class")) {
              if (in == null) throw new ClassNotFoundException(name);
              byte[] bytes = in.readAllBytes();
              return defineClass(name, bytes, 0, bytes.length);
            }
            catch (IOException e) {
              throw new ClassNotFoundException(name, e);
            }
          }
        }
      };
      Class<?> log = Class.forName(LOG_CLASS, true, isolated);
      assertNotSame(ErlangMacroLayerLog.class, log);
      return log;
    }
    finally {
      if (old == null) System.clearProperty(PROPERTY);
      else System.setProperty(PROPERTY, old);
    }
  }

  private static final class LogComputable implements Computable<Boolean> {
    @Override
    public Boolean compute() {
      ErlangMacroLayerLog.event("BUILD", "computable.erl", 0, 0, 0, "", "");
      return true;
    }
  }

  private static final class LogCachingReference {
    void log() {
      ErlangMacroLayerLog.event("BUILD", "reference.erl", 0, 0, 0, "", "");
    }
  }
}
