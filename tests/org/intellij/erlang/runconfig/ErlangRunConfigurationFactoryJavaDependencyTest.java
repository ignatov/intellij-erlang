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

package org.intellij.erlang.runconfig;

import com.intellij.compiler.options.CompileStepBeforeRun;
import com.intellij.execution.BeforeRunTask;
import com.intellij.execution.configurations.ConfigurationFactory;
import com.intellij.execution.configurations.ConfigurationType;
import com.intellij.ide.plugins.IdeaPluginDescriptor;
import com.intellij.ide.plugins.PluginManagerCore;
import com.intellij.openapi.application.PathManager;
import com.intellij.openapi.extensions.PluginId;
import com.intellij.openapi.util.Key;
import org.intellij.erlang.console.ErlangConsoleRunConfigurationType;
import org.intellij.erlang.rebar.runner.RebarEunitRunConfigurationFactory;
import org.intellij.erlang.rebar.runner.RebarEunitRunConfigurationType;
import org.intellij.erlang.rebar.runner.RebarRunConfigurationFactory;
import org.intellij.erlang.rebar.runner.RebarRunConfigurationType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * These run configuration types are registered for every IDE, and the dependency of the plugin on Java is optional,
 * so their configuration factories must not reference classes from the Java plugin: in PyCharm, WebStorm and the like
 * they do not exist.
 */
public class ErlangRunConfigurationFactoryJavaDependencyTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final Pattern CLASS_NAME = Pattern.compile("(?:com|org)/[A-Za-z0-9_/$]+");

  public void testFactoriesUseNoClassOfTheJavaPlugin() throws IOException {
    IdeaPluginDescriptor java = PluginManagerCore.getPlugin(PluginId.getId("com.intellij.java"));
    assertNotNull("the Java plugin is expected on the test classpath", java);
    Path javaPluginPath = java.getPluginPath();

    ConfigurationType[] types = {
      ErlangConsoleRunConfigurationType.getInstance(),
      RebarRunConfigurationType.getInstance(),
      RebarEunitRunConfigurationType.getInstance(),
    };

    Set<String> fromJavaPlugin = new TreeSet<>();
    for (ConfigurationType type : types) {
      for (ConfigurationFactory factory : type.getConfigurationFactories()) {
        Class<?> factoryClass = factory.getClass();
        for (String referenced : referencedClasses(factoryClass)) {
          String root = PathManager.getResourceRoot(factoryClass.getClassLoader(), referenced + ".class");
          if (root != null && Path.of(root).startsWith(javaPluginPath)) {
            fromJavaPlugin.add(factoryClass.getSimpleName() + " -> " + referenced);
          }
        }
      }
    }
    assertEmpty(fromJavaPlugin);
  }

  public void testConfigureBeforeRunTaskDefaultsDisablesMakeTask() {
    ConfigurationType[] types = {
      ErlangConsoleRunConfigurationType.getInstance(),
      RebarRunConfigurationType.getInstance(),
      RebarEunitRunConfigurationType.getInstance(),
    };

    for (ConfigurationType type : types) {
      for (ConfigurationFactory factory : type.getConfigurationFactories()) {
        CompileStepBeforeRun.MakeBeforeRunTask makeTask = new CompileStepBeforeRun.MakeBeforeRunTask();
        makeTask.setEnabled(true);
        factory.configureBeforeRunTaskDefaults(CompileStepBeforeRun.ID, makeTask);
        assertFalse(factory.getClass().getSimpleName() + " should disable Make before-run task", makeTask.isEnabled());
      }
    }
  }

  public void testConfigureBeforeRunTaskDefaultsLeavesOtherTasksEnabled() {
    Key<DummyBeforeRunTask> otherKey = Key.create("OtherBeforeRunTask");
    ConfigurationType[] types = {
      ErlangConsoleRunConfigurationType.getInstance(),
      RebarRunConfigurationType.getInstance(),
      RebarEunitRunConfigurationType.getInstance(),
    };

    for (ConfigurationType type : types) {
      for (ConfigurationFactory factory : type.getConfigurationFactories()) {
        DummyBeforeRunTask otherTask = new DummyBeforeRunTask(otherKey);
        otherTask.setEnabled(true);
        factory.configureBeforeRunTaskDefaults(otherKey, otherTask);
        assertTrue(factory.getClass().getSimpleName() + " should leave unrelated before-run task enabled", otherTask.isEnabled());
      }
    }

    for (ConfigurationFactory factory : new ConfigurationFactory[]{
      RebarRunConfigurationFactory.getInstance(),
      RebarEunitRunConfigurationFactory.getInstance()
    }) {
      DummyBeforeRunTask otherTask = new DummyBeforeRunTask(otherKey);
      otherTask.setEnabled(true);
      factory.configureBeforeRunTaskDefaults(null, otherTask);
      assertTrue(factory.getClass().getSimpleName() + " should tolerate null providerID without disabling task", otherTask.isEnabled());
    }
  }

  private static final class DummyBeforeRunTask extends BeforeRunTask<DummyBeforeRunTask> {
    private DummyBeforeRunTask(Key<DummyBeforeRunTask> providerId) {
      super(providerId);
    }
  }

  private static Set<String> referencedClasses(Class<?> clazz) throws IOException {
    String classFile = clazz.getSimpleName() + ".class";
    try (InputStream in = clazz.getResourceAsStream(classFile)) {
      assertNotNull(classFile, in);
      String text = new String(in.readAllBytes(), StandardCharsets.ISO_8859_1);
      Set<String> names = new TreeSet<>();
      Matcher matcher = CLASS_NAME.matcher(text);
      while (matcher.find()) names.add(matcher.group());
      return names;
    }
  }
}
