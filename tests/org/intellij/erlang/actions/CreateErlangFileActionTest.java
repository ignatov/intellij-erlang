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

package org.intellij.erlang.actions;

import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import com.intellij.ide.actions.CreateFileFromTemplateDialog;
import com.intellij.ide.fileTemplates.FileTemplateManager;
import com.intellij.ide.fileTemplates.FileTemplateUtil;
import com.intellij.ide.fileTemplates.impl.CustomFileTemplate;
import com.intellij.openapi.ui.InputValidatorEx;
import com.intellij.psi.PsiDirectory;
import com.intellij.psi.PsiErrorElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.util.PsiTreeUtil;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.statistics.ErlangUsageCollector;
import org.intellij.erlang.statistics.ErlangUsageStatistics;
import org.intellij.erlang.template.ErlangCreateFromTemplateHandler;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;

import java.lang.reflect.Proxy;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

public class CreateErlangFileActionTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final List<String> TEMPLATES = List.of(
    "Erlang Module", "Erlang Header", "Erlang EUnit Tests",
    "Erlang Application", "Erlang Application Minimal", "Erlang Application Resource File",
    "Erlang Supervisor Legacy", "Erlang Supervisor", "Erlang Supervisor Minimal",
    "Erlang Gen Server", "Erlang Gen Server Minimal",
    "Erlang Gen Statem", "Erlang Gen FSM", "Erlang Gen FSM Minimal", "Erlang Gen Event");

  private String myTitle;
  private final List<String> myKinds = new ArrayList<>();
  private final List<String> myTemplates = new ArrayList<>();
  private InputValidatorEx myValidator;

  @Override
  protected void tearDown() throws Exception {
    try {
      ErlangUsageStatistics.getInstance().resetForTests();
      ErlangUsageStatistics.setAllowedForTests(null);
      ErlangUsageStatistics.setErlangProjectForTests(getProject(), null);
    }
    catch (Throwable e) {
      addSuppressedException(e);
    }
    finally {
      super.tearDown();
    }
  }

  public void testDialogOffersEveryErlangTemplate() {
    buildDialog();
    assertEquals("Create a new Erlang file from template", myTitle);
    assertEquals(TEMPLATES, myTemplates);
    assertEquals(TEMPLATES.size(), myKinds.size());
    assertEquals("Empty module", myKinds.get(0));
    assertEquals("Header file", myKinds.get(1));
    assertEquals("OTP gen_event", myKinds.get(myKinds.size() - 1));
    FileTemplateManager manager = FileTemplateManager.getInstance(getProject());
    for (String template : myTemplates) {
      assertNotNull(template, manager.findInternalTemplate(template));
    }
  }

  public void testValidatorAcceptsFileName() {
    buildDialog();
    assertNotNull(myValidator);
    assertTrue(myValidator.checkInput("my_module"));
    assertTrue(myValidator.canClose("my_module"));
    assertNull(myValidator.getErrorText("my_module"));
  }

  public void testValidatorRejectsEmptyName() {
    buildDialog();
    assertFalse(myValidator.checkInput(""));
    assertFalse(myValidator.canClose(""));
    assertEquals("'' is not a valid Erlang module name", myValidator.getErrorText(""));
    assertEquals("'null' is not a valid Erlang module name", myValidator.getErrorText(null));
  }

  public void testValidatorRejectsNameThatIsNotAFileName() {
    buildDialog();
    assertFalse(myValidator.checkInput("my/module"));
    assertFalse(myValidator.canClose("my/module"));
    assertEquals("'my/module' is not a valid Erlang module name", myValidator.getErrorText("my/module"));
  }

  public void testActionName() {
    assertEquals("New Erlang File", new CreateErlangFileAction().getActionName(directory(), "my_module", "Erlang Module"));
  }

  public void testActionsAreEqual() {
    CreateErlangFileAction action = new CreateErlangFileAction();
    assertEquals(action, new CreateErlangFileAction());
    assertEquals(action.hashCode(), new CreateErlangFileAction().hashCode());
    assertFalse(action.equals(new Object()));
  }

  public void testCreateModuleCountsNewFile() {
    ErlangUsageCollector collector = startCounting();
    PsiFile file = new CreateErlangFileAction().createFile("my_module", "Erlang Module", directory());
    assertNotNull(file);
    assertEquals("my_module.erl", file.getName());
    assertInstanceOf(file, ErlangFile.class);
    assertTrue(file.getText(), file.getText().contains("-module(my_module).\n"));
    assertTrue(file.getText(), file.getText().endsWith("%% API\n-export([]).\n"));
    assertNull(file.getText(), PsiTreeUtil.findChildOfType(file, PsiErrorElement.class));
    JsonObject properties = previewProperties(collector);
    assertEquals(1, properties.get("new_file_module").getAsInt());
    assertFalse(properties.has("new_file_header"));
  }

  public void testCreateHeaderCountsNewFile() {
    ErlangUsageCollector collector = startCounting();
    PsiFile file = new CreateErlangFileAction().createFile("my_header", "Erlang Header", directory());
    assertNotNull(file);
    assertEquals("my_header.hrl", file.getName());
    assertEquals(ErlangFileType.HEADER, file.getFileType());
    assertFalse(file.getText(), file.getText().contains("-module("));
    JsonObject properties = previewProperties(collector);
    assertEquals(1, properties.get("new_file_header").getAsInt());
    assertFalse(properties.has("new_file_module"));
  }

  public void testCreateModuleQuotesNameThatIsNotAnAtom() {
    PsiFile file = new CreateErlangFileAction().createFile("My-Module", "Erlang Module", directory());
    assertNotNull(file);
    assertEquals("My-Module.erl", file.getName());
    assertTrue(file.getText(), file.getText().contains("-module('My-Module').\n"));
  }

  public void testCreateGenServerWithExtensionInName() {
    PsiFile file = new CreateErlangFileAction().createFile("my_server.erl", "Erlang Gen Server", directory());
    assertNotNull(file);
    assertEquals("my_server.erl", file.getName());
    assertTrue(file.getText(), file.getText().contains("-record(my_server_state, {}).\n"));
    assertNull(file.getText(), PsiTreeUtil.findChildOfType(file, PsiErrorElement.class));
  }

  public void testCreateGenServerWithoutExtensionInName() {
    PsiFile file = new CreateErlangFileAction().createFile("my_server", "Erlang Gen Server", directory());
    assertNotNull(file);
    assertEquals("my_server.erl", file.getName());
    assertTrue(file.getText(), file.getText().contains("-record(my_server_state, {}).\n"));
    assertNull(file.getText(), PsiTreeUtil.findChildOfType(file, PsiErrorElement.class));
  }

  public void testCreateGenServerWithNameThatNeedsQuotes() {
    PsiFile file = new CreateErlangFileAction().createFile("MyServer", "Erlang Gen Server", directory());
    assertNotNull(file);
    assertEquals("MyServer.erl", file.getName());
    assertTrue(file.getText(), file.getText().contains("-module('MyServer').\n"));
    assertTrue(file.getText(), file.getText().contains("-record('MyServer_state', {}).\n"));
    assertFalse(file.getText(), file.getText().contains("'MyServer'_state"));
    assertNull(file.getText(), PsiTreeUtil.findChildOfType(file, PsiErrorElement.class));
  }

  public void testCreateMinimalApplicationWithNameThatNeedsQuotes() {
    PsiFile file = new CreateErlangFileAction().createFile("my-app", "Erlang Application Minimal", directory());
    assertNotNull(file);
    assertEquals("my-app.erl", file.getName());
    assertTrue(file.getText(), file.getText().contains("-module('my-app').\n"));
    assertTrue(file.getText(), file.getText().contains("'my-app_sup':start_link().\n"));
    assertFalse(file.getText(), file.getText().contains("'my-app'_sup"));
    assertNull(file.getText(), PsiTreeUtil.findChildOfType(file, PsiErrorElement.class));
  }

  public void testCreateAllStateTemplatesWithNameThatNeedsQuotes() {
    List<String> stateTemplates = List.of(
      "Erlang Gen Server", "Erlang Gen Server Minimal",
      "Erlang Gen FSM", "Erlang Gen FSM Minimal",
      "Erlang Gen Statem", "Erlang Gen Event");
    List<String> names = List.of("MyServer", "my-server", "1st", "my server", "my$server", "MyEvent.erl");
    for (int i = 0; i < stateTemplates.size(); i++) {
      String template = stateTemplates.get(i);
      String inputName = names.get(i);
      String baseName = inputName.endsWith(".erl") ? inputName.substring(0, inputName.length() - 4) : inputName;
      PsiFile file = new CreateErlangFileAction().createFile(inputName, template, directory());
      assertNotNull(template + " / " + inputName, file);
      assertEquals(baseName + ".erl", file.getName());
      String text = file.getText();
      assertTrue(template + ":\n" + text, text.contains("-module('" + baseName + "').\n"));
      assertTrue(template + ":\n" + text, text.contains("-record('" + baseName + "_state', {}).\n"));
      assertTrue(template + ":\n" + text, text.contains("#'" + baseName + "_state'{}"));
      assertFalse(template + ":\n" + text, text.contains("'" + baseName + "'_state"));
      assertNull(template + ":\n" + text, PsiTreeUtil.findChildOfType(file, PsiErrorElement.class));
    }
  }

  public void testCreateMinimalApplicationWithExtensionAndNameThatNeedsQuotes() {
    PsiFile file = new CreateErlangFileAction().createFile("my-app.erl", "Erlang Application Minimal", directory());
    assertNotNull(file);
    assertEquals("my-app.erl", file.getName());
    assertTrue(file.getText(), file.getText().contains("-module('my-app').\n"));
    assertTrue(file.getText(), file.getText().contains("'my-app_sup':start_link().\n"));
    assertFalse(file.getText(), file.getText().contains("'my-app'_sup"));
    assertNull(file.getText(), PsiTreeUtil.findChildOfType(file, PsiErrorElement.class));
  }

  public void testCustomTemplatePreservesOperatorAfterQuotedNameAtom() throws Exception {
    CustomFileTemplate template = new CustomFileTemplate("custom_op", "erl");
    template.setReformatCode(false);
    template.setText("-module(${NAME_ATOM}).\nf(X) -> X =:= ${NAME_ATOM}andalso true.\n");
    PsiFile file = (PsiFile) FileTemplateUtil.createFromTemplate(template, "MyServer", null, directory());
    assertNotNull(file);
    assertTrue(file.getText(), file.getText().contains("f(X) -> X =:= 'MyServer'andalso true.\n"));
    assertNull(file.getText(), PsiTreeUtil.findChildOfType(file, PsiErrorElement.class));
  }

  public void testCustomTemplatePreservesStringLiteralContainingQuotedName() throws Exception {
    CustomFileTemplate template = new CustomFileTemplate("custom_str", "erl");
    template.setReformatCode(false);
    template.setText("-module(${NAME_ATOM}).\nf() -> \"'MyServer'_state\".\n");
    PsiFile file = (PsiFile) FileTemplateUtil.createFromTemplate(template, "MyServer", null, directory());
    assertNotNull(file);
    assertTrue(file.getText(), file.getText().contains("f() -> \"'MyServer'_state\".\n"));
    assertNull(file.getText(), PsiTreeUtil.findChildOfType(file, PsiErrorElement.class));
  }

  public void testPreparePropertiesPopulatesSuffixedAtomsWhenMissing() {
    Map<String, Object> props = new HashMap<>();
    props.put("NAME", "My-App");
    new ErlangCreateFromTemplateHandler().prepareProperties(props);
    assertEquals("'My-App'", props.get("NAME_ATOM"));
    assertEquals("'My-App_state'", props.get("NAME_STATE_ATOM"));
    assertEquals("'My-App_sup'", props.get("NAME_SUP_ATOM"));
  }

  public void testCreateAppResourceKeepsExtensionOfAnotherKind() {
    PsiFile file = new CreateErlangFileAction().createFile("my_app.erl", "Erlang Application Resource File", directory());
    assertNotNull(file);
    assertEquals("my_app.erl.app", file.getName());
    assertTrue(file.getText(), file.getText().contains("{application, 'my_app.erl', ["));
  }

  public void testCreateAppResourceWithExtensionInName() {
    PsiFile file = new CreateErlangFileAction().createFile("my_app.app", "Erlang Application Resource File", directory());
    assertNotNull(file);
    assertEquals("my_app.app", file.getName());
    assertTrue(file.getText(), file.getText().contains("{application, my_app, ["));
  }

  private void buildDialog() {
    CreateFileFromTemplateDialog.Builder builder = (CreateFileFromTemplateDialog.Builder)Proxy.newProxyInstance(
      getClass().getClassLoader(), new Class<?>[]{CreateFileFromTemplateDialog.Builder.class}, (proxy, method, args) -> {
        switch (method.getName()) {
          case "setTitle" -> myTitle = (String)args[0];
          case "addKind" -> {
            myKinds.add((String)args[0]);
            myTemplates.add((String)args[2]);
          }
          case "setValidator" -> myValidator = (InputValidatorEx)args[0];
          default -> fail("unexpected call of " + method.getName());
        }
        return proxy;
      });
    new CreateErlangFileAction().buildDialog(getProject(), directory(), builder);
  }

  @NotNull
  private PsiDirectory directory() {
    PsiDirectory directory = myFixture.getPsiManager().findDirectory(myFixture.getTempDirFixture().getFile(""));
    assertNotNull(directory);
    return directory;
  }

  @NotNull
  private ErlangUsageCollector startCounting() {
    ErlangUsageStatistics.getInstance().resetForTests();
    ErlangUsageStatistics.setAllowedForTests(true);
    ErlangUsageStatistics.setErlangProjectForTests(getProject(), true);
    ErlangUsageCollector collector = ErlangUsageStatistics.getInstance().getCollector();
    collector.setEnabled(true);
    return collector;
  }

  @NotNull
  private static JsonObject previewProperties(@NotNull ErlangUsageCollector collector) {
    return JsonParser.parseString(collector.previewToday()).getAsJsonObject().getAsJsonArray("events").get(0).getAsJsonObject()
      .getAsJsonObject("event_properties");
  }
}
