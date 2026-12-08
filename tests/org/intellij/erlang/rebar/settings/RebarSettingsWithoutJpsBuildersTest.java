/*
 * Copyright 2012-2026 Sergey Ignatov
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 * http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.intellij.erlang.rebar.settings;

import com.intellij.openapi.util.io.FileUtil;
import junit.framework.TestCase;

import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;

// CLion, Rider and the other small IDEs do not ship the JPS builders (org.jetbrains.jps.incremental), see #2123.
public class RebarSettingsWithoutJpsBuildersTest extends TestCase {
  public void testRebarEscriptPathWithoutJpsBuilders() throws Exception {
    File escript = new File(FileUtil.createTempDirectory("rebar_bin", null), "rebar3");
    FileUtil.writeToFile(escript, "");
    Class<?> settingsClass = new WithoutJpsBuildersClassLoader().loadClass(RebarSettings.class.getName());
    Object settings = settingsClass.getConstructor().newInstance();
    settingsClass.getMethod("setRebarPath", String.class).invoke(settings, escript.getPath());
    Method getRebarEscriptPath = settingsClass.getMethod("getRebarEscriptPath");
    try {
      assertEquals(escript.getPath(), getRebarEscriptPath.invoke(settings));
    }
    catch (InvocationTargetException e) {
      throw new AssertionError("getRebarEscriptPath needs a class of the JPS builders: " + e.getCause(), e.getCause());
    }
  }

  // The helpers that the Rebar settings page, the rebar run configurations and the rebar import call.
  public void testRebarScriptHelpersWithoutJpsBuilders() throws Exception {
    File script = new File(FileUtil.createTempDirectory("rebar_bin", null), "rebar3");
    FileUtil.writeToFile(script, "#!/bin/sh\nexec erl\n");
    String sdkHome = FileUtil.createTempDirectory("erlang_sdk", null).getPath();
    Class<?> utilClass = new WithoutJpsBuildersClassLoader().loadClass("org.intellij.erlang.jps.rebar.RebarScriptUtil");
    try {
      assertEquals(Boolean.FALSE, utilClass.getMethod("isEscript", String.class).invoke(null, script.getPath()));
      String path = (String)utilClass.getMethod("getPathWithSdkFirst", String.class, String.class).invoke(null, sdkHome, "/usr/bin");
      assertEquals(new File(sdkHome, "bin").getPath() + File.pathSeparator + "/usr/bin", path);
    }
    catch (InvocationTargetException e) {
      throw new AssertionError("RebarScriptUtil needs a class of the JPS builders: " + e.getCause(), e.getCause());
    }
  }

  // Defines the plugin's classes itself and hides the JPS builders, as the plugin class loader of a small IDE does.
  private static final class WithoutJpsBuildersClassLoader extends ClassLoader {
    WithoutJpsBuildersClassLoader() {
      super(RebarSettingsWithoutJpsBuildersTest.class.getClassLoader());
    }

    @Override
    protected Class<?> loadClass(String name, boolean resolve) throws ClassNotFoundException {
      synchronized (getClassLoadingLock(name)) {
        if (name.startsWith("org.jetbrains.jps.incremental.")) throw new ClassNotFoundException(name);
        if (!name.startsWith("org.intellij.erlang.")) return super.loadClass(name, resolve);
        Class<?> loaded = findLoadedClass(name);
        if (loaded != null) return loaded;
        try (InputStream stream = getParent().getResourceAsStream(name.replace('.', '/') + ".class")) {
          if (stream == null) throw new ClassNotFoundException(name);
          byte[] bytes = stream.readAllBytes();
          return defineClass(name, bytes, 0, bytes.length);
        }
        catch (IOException e) {
          throw new ClassNotFoundException(name, e);
        }
      }
    }
  }
}
