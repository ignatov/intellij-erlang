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

package org.intellij.erlang.utils;

import org.junit.platform.launcher.TestExecutionListener;

import java.io.File;
import java.util.List;

/**
 * Gives each test JVM of a Gradle test task with several forks its own config, system, log and temporary directories.
 * The forks get the same sandbox of the task, where two IDEs at once would share the indices, the file system
 * caches, the settings, the log and the temporary files. The JUnit Platform launcher creates this listener before it loads a test class,
 * so the paths are set before the IDE reads them.
 */
public final class ErlangTestForkDirectories implements TestExecutionListener {
  static {
    String worker = System.getProperty("org.gradle.test.worker");
    if (worker != null && Integer.getInteger("erlang.test.forks", 1) > 1) {
      for (String property : List.of("idea.config.path", "idea.system.path", "idea.log.path")) {
        String path = System.getProperty(property);
        if (path != null) {
          System.setProperty(property, path + File.separator + "fork-" + worker);
        }
      }
      // Tests count and delete what they find in the temporary directory.
      File temp = new File(System.getProperty("java.io.tmpdir"), "erlang-test-fork-" + worker);
      if (temp.isDirectory() || temp.mkdirs()) {
        System.setProperty("java.io.tmpdir", temp.getPath());
      }
    }
  }
}
