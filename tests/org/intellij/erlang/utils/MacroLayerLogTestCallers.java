package org.intellij.erlang.utils;

/**
 * Callers outside the macro layer's package whose class names the stack summary of the macro layer's build log skips
 * (they contain "Computable" and "CachingReference"). Used by {@code ErlangMacroLayerLogTest}.
 */
public final class MacroLayerLogTestCallers {
  private MacroLayerLogTestCallers() {
  }

  public static final class RunComputable {
    public static void run(Runnable r) {
      r.run();
    }
  }

  public static final class RunCachingReference {
    public static void run(Runnable r) {
      r.run();
    }
  }
}
