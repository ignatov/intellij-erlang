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

package org.intellij.erlang.settings;

import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.options.Configurable;
import com.intellij.openapi.options.ConfigurableEP;
import com.intellij.openapi.options.ex.ConfigurableWrapper;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.concurrent.TimeUnit;

public class ErlangExternalToolsConfigurableTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  // Find Action asks every settings page for its id on a background thread (GotoActionModel.getConfigurablesNames);
  // answering must not create the page, whose constructor builds Swing components (#1928)
  public void testGetIdOffEdtDoesNotCreateConfigurable() throws Exception {
    ConfigurableEP<Configurable> ep = null;
    for (ConfigurableEP<Configurable> candidate : Configurable.PROJECT_CONFIGURABLE.getExtensions(getProject())) {
      if (ErlangExternalToolsConfigurable.class.getName().equals(candidate.instanceClass)) ep = candidate;
    }
    assertNotNull("projectConfigurable of ErlangExternalToolsConfigurable is not registered", ep);
    ConfigurableWrapper wrapper = (ConfigurableWrapper)ConfigurableWrapper.wrapConfigurable(ep);
    String id = ApplicationManager.getApplication().executeOnPooledThread(wrapper::getId).get(1, TimeUnit.MINUTES);
    assertEquals(ErlangExternalToolsConfigurable.ERLANG_RELATED_TOOLS, id);
    assertNull("getId created ErlangExternalToolsConfigurable off the EDT", wrapper.getRawConfigurable());
  }
}
