/*
 * Copyright 2012-2015 Sergey Ignatov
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

package org.intellij.erlang.marker;

import com.intellij.codeInsight.daemon.GutterMark;
import com.intellij.codeInsight.daemon.LineMarkerInfo;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.editor.Document;
import com.intellij.openapi.projectRoots.ProjectJdkTable;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.roots.ProjectRootManager;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.ArrayList;
import java.util.List;

public class ErlangBehaviourMarkerProviderTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected String getTestDataPath() {
    return "testData/marker/behaviour/";
  }

  /** #1696: a callback whose name is quoted gets one Implements callback icon, as a plain name does. */
  public void testQuotedCallbackNameHasOneMarker() {
    myFixture.configureByFiles("m.erl", "b.erl");
    assertEquals(List.of("5: Implements callback ''my-cb'/0'",
                         "7: Implements callback 'init/1'",
                         "9: Implements callback 'plain/0'"), callbackMarkers());
  }

  /** #1831: a call that the parser's recovery split off a function (setup?PAR, terminate(a, b).) implements no callback. */
  public void testCallAfterSplitFormHasNoMarker() {
    myFixture.configureByFiles("splitForm.erl", "splitFormBehaviour.erl");
    assertEquals(List.of("13: Implements callback 'terminate/2'"), callbackMarkers());
  }

  public void testUnquotedMaybeCallbackHasMarkerOnPreOtp25Sdk() {
    Sdk sdk = ErlangSdkType.createMockSdk("testData/mockSdk-R15B02/", new ErlangSdkRelease("24", "12.0"));
    Sdk prevSdk = ProjectRootManager.getInstance(getProject()).getProjectSdk();
    ApplicationManager.getApplication().runWriteAction(() -> {
      ProjectJdkTable.getInstance().addJdk(sdk, getTestRootDisposable());
      ProjectRootManager.getInstance(getProject()).setProjectSdk(sdk);
    });
    try {
      myFixture.addFileToProject("b_maybe.erl", "-module(b_maybe).\n-callback maybe() -> ok.\n");
      myFixture.configureByText("m_maybe.erl", "-module(m_maybe).\n-behaviour(b_maybe).\n-export([maybe/0]).\nmaybe() -> ok.\n");
      assertEquals(List.of("4: Implements callback ''maybe'/0'"), callbackMarkers());
    }
    finally {
      ApplicationManager.getApplication().runWriteAction(() -> ProjectRootManager.getInstance(getProject()).setProjectSdk(prevSdk));
    }
  }

  private List<String> callbackMarkers() {
    Document document = myFixture.getEditor().getDocument();
    List<String> marked = new ArrayList<>();
    for (GutterMark mark : myFixture.findAllGutters()) {
      String tooltip = mark.getTooltipText();
      if (tooltip != null && tooltip.startsWith("Implements callback") && mark instanceof LineMarkerInfo.LineMarkerGutterIconRenderer<?> r) {
        marked.add((document.getLineNumber(r.getLineMarkerInfo().startOffset) + 1) + ": " + tooltip);
      }
    }
    return marked;
  }
}
