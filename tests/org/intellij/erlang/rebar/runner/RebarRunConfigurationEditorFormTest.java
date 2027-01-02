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

package org.intellij.erlang.rebar.runner;

import com.intellij.execution.configuration.EnvironmentVariablesData;
import com.intellij.openapi.options.ConfigurationException;
import com.intellij.openapi.util.Disposer;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.Map;

public class RebarRunConfigurationEditorFormTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  public void testEditorKeepsEnvironment() throws ConfigurationException {
    EnvironmentVariablesData envData = EnvironmentVariablesData.create(Map.of("ERL_LIBS", "/opt/erlang/libs"), false);
    RebarRunConfiguration configuration = new RebarRunConfiguration("rebar", getProject());
    configuration.setCommand("eunit");
    configuration.setWorkingDirectory("/repo/services/foo");
    configuration.setEnvData(envData);
    RebarRunConfiguration edited = new RebarRunConfiguration("rebar", getProject());

    RebarRunConfigurationEditorForm editor = new RebarRunConfigurationEditorForm(getProject());
    try {
      editor.resetFrom(configuration);
      editor.applyTo(edited);
    }
    finally {
      Disposer.dispose(editor);
    }
    assertEquals(envData, edited.getEnvData());
    assertEquals("eunit", edited.getCommand());
    assertEquals("/repo/services/foo", edited.getWorkingDirectory());
  }
}
