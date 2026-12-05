/*
 * Copyright 2012-2014 Sergey Ignatov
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

package org.intellij.erlang.inspection;

import com.intellij.ide.IdeDeprecatedMessagesBundle;
import com.intellij.ide.actions.ShowSettingsUtilImpl;
import com.intellij.openapi.Disposable;
import com.intellij.openapi.application.Application;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.application.ex.ApplicationEx;
import com.intellij.openapi.fileEditor.FileEditor;
import com.intellij.openapi.fileEditor.FileEditorManager;
import com.intellij.openapi.module.Module;
import com.intellij.openapi.module.ModuleUtilCore;
import com.intellij.openapi.options.ShowSettingsUtil;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.project.ProjectBundle;
import com.intellij.openapi.projectRoots.JavaSdk;
import com.intellij.openapi.projectRoots.ProjectJdkTable;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.projectRoots.SdkTypeId;
import com.intellij.openapi.roots.ModuleRootManager;
import com.intellij.openapi.roots.ModuleRootModificationUtil;
import com.intellij.openapi.roots.ProjectRootManager;
import com.intellij.openapi.roots.ui.configuration.SdkPopup;
import com.intellij.openapi.roots.ui.configuration.SdkPopupBuilder;
import com.intellij.openapi.roots.ui.configuration.SdkPopupFactory;
import com.intellij.openapi.util.Condition;
import com.intellij.openapi.util.Disposer;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.openapi.vfs.limits.FileSizeLimit;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiManager;
import com.intellij.testFramework.LightVirtualFile;
import com.intellij.testFramework.ServiceContainerUtil;
import com.intellij.ui.EditorNotificationPanel;
import com.intellij.ui.HyperlinkLabel;
import com.intellij.util.ui.UIUtil;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.ErlangLanguage;
import org.intellij.erlang.sdk.ErlangSdkForSmallIdes;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.sdk.ErlangSystemUtil;
import org.intellij.erlang.settings.ErlangExternalToolsConfigurable;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import javax.swing.*;
import java.lang.reflect.Array;
import java.lang.reflect.InvocationHandler;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Proxy;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;
import java.util.function.Function;

public class ErlangSdkNotificationProviderTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  public ErlangSdkNotificationProviderTest() {
  }

  protected ErlangSdkNotificationProviderTest(boolean isSmallIde) {
    super(isSmallIde);
  }

  // the light project of this test has no SDK on the project or the module
  public void testBannerShownWithoutSdk() {
    VirtualFile file = myFixture.configureByText("a.erl", "-module(a).\n").getVirtualFile();
    assertNotNull("no 'Project SDK is not defined' banner for an .erl file without an Erlang SDK", collectNotificationData(file));
  }

  public void testBannerShownForHeaderWithoutSdk() {
    VirtualFile file = myFixture.configureByText("a.hrl", "-define(A, 1).\n").getVirtualFile();
    assertNotNull("no 'Project SDK is not defined' banner for an .hrl file without an Erlang SDK", collectNotificationData(file));
  }

  // *.config files are Erlang terms files, but a web.config of a non-Erlang project holds XML
  public void testNoBannerForWebConfigWithoutSdk() {
    VirtualFile file = myFixture.configureByText("web.config", "<configuration/>\n").getVirtualFile();
    assertNull("a 'Project SDK is not defined' banner for web.config", collectNotificationData(file));
  }

  // small IDEs keep the Erlang SDK in their own setting, so the project SDK does not matter there
  public void testNonErlangProjectSdk() {
    Sdk jdk = ProjectJdkTable.getInstance().createSdk("mock jdk", JavaSdk.getInstance());
    try {
      ApplicationManager.getApplication().runWriteAction(() -> {
        ProjectJdkTable.getInstance().addJdk(jdk);
        ProjectRootManager.getInstance(getProject()).setProjectSdk(jdk);
      });
      VirtualFile file = myFixture.configureByText("a.erl", "-module(a).\n").getVirtualFile();
      Object banner = collectNotificationData(file);
      if (ErlangSystemUtil.isSmallIde()) {
        assertNotNull("no 'Project SDK is not defined' banner in a small IDE without an Erlang SDK", banner);
      }
      else {
        assertNull("a 'Project SDK is not defined' banner in a project whose SDK is a JDK", banner);
      }
    }
    finally {
      ApplicationManager.getApplication().runWriteAction(() -> {
        ProjectRootManager.getInstance(getProject()).setProjectSdk(null);
        ProjectJdkTable.getInstance().removeJdk(jdk);
      });
    }
  }

  public void testNoBannerWithSdk() {
    String sdkHome = "testData/mockSdk-R15B02/";
    Sdk sdk = ErlangSdkType.createMockSdk(sdkHome, ErlangSdkRelease.V_R15B02);
    try {
      if (ErlangSystemUtil.isSmallIde()) {
        ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), sdkHome);
      }
      else {
        ApplicationManager.getApplication().runWriteAction(() -> {
          ProjectJdkTable.getInstance().addJdk(sdk);
          ProjectRootManager.getInstance(getProject()).setProjectSdk(sdk);
        });
      }
      VirtualFile file = myFixture.configureByText("a.erl", "-module(a).\n").getVirtualFile();
      assertNull("a 'Project SDK is not defined' banner for an .erl file with an Erlang SDK", collectNotificationData(file));
    }
    finally {
      if (ErlangSystemUtil.isSmallIde()) {
        ErlangSdkForSmallIdes.setUpOrUpdateSdk(getProject(), "");
      }
      else {
        ApplicationManager.getApplication().runWriteAction(() -> ProjectRootManager.getInstance(getProject()).setProjectSdk(null));
      }
    }
  }

  // the provider returns null in unit test mode, so it is called with an application that is not in unit test mode
  private Object collectNotificationData(VirtualFile file) {
    Application application = ApplicationManager.getApplication();
    Application notInUnitTestMode = (Application)Proxy.newProxyInstance(
      application.getClass().getClassLoader(), new Class<?>[]{ApplicationEx.class}, (proxy, method, args) -> {
        if (method.getName().equals("isUnitTestMode") && method.getParameterCount() == 0) return false;
        try {
          return method.invoke(application, args);
        }
        catch (InvocationTargetException e) {
          throw e.getCause();
        }
      });
    Disposable disposable = Disposer.newDisposable();
    try {
      ApplicationManager.setApplication(notInUnitTestMode, disposable);
      return new ErlangSdkNotificationProvider().collectNotificationData(getProject(), file);
    }
    finally {
      Disposer.dispose(disposable);
    }
  }

  public void testBannerText() {
    EditorNotificationPanel panel = createPanel(myFixture.configureByText("a.erl", "-module(a).\n"));
    assertEquals(IdeDeprecatedMessagesBundle.message("project.sdk.not.defined"), panel.getText());
    assertEquals(ProjectBundle.message("project.sdk.setup"), getSetupSdkLabel(panel).getText());
  }

  // small IDEs set the Erlang SDK in their settings page, the others choose an Erlang SDK in a popup
  public void testSetupSdkAction() {
    PsiFile file = myFixture.configureByText("a.erl", "-module(a).\n");
    SdkPopupRecorder popup = replaceSdkPopupFactory();
    SettingsRecorder settings = replaceShowSettingsUtil();
    getSetupSdkLabel(createPanel(file)).doClick();
    if (ErlangSystemUtil.isSmallIde()) {
      assertEquals(List.of(ErlangExternalToolsConfigurable.ERLANG_RELATED_TOOLS), settings.pages);
      assertSame(getProject(), settings.project);
      assertEmpty(popup.builderCalls.keySet());
      assertNull(popup.shownIn);
    }
    else {
      assertEmpty(settings.pages);
      assertSame(getProject(), popup.arg("withProject"));
      assertSame(file, popup.arg("updateSdkForFile"));
      assertSame(getProject(), popup.shownIn);
    }
  }

  public void testSdkPopupListsOnlyErlangSdks() {
    SdkPopupRecorder popup = replaceSdkPopupFactory();
    SettingsRecorder settings = replaceShowSettingsUtil();
    getSetupSdkLabel(createPanel(myFixture.configureByText("a.erl", "-module(a).\n"))).doClick();
    if (ErlangSystemUtil.isSmallIde()) {
      assertNull(popup.arg("withSdkTypeFilter"));
      assertEquals(List.of(ErlangExternalToolsConfigurable.ERLANG_RELATED_TOOLS), settings.pages);
    }
    else {
      @SuppressWarnings("unchecked")
      Condition<SdkTypeId> filter = (Condition<SdkTypeId>)popup.arg("withSdkTypeFilter");
      assertNotNull("the SDK popup has no SDK type filter", filter);
      assertTrue(filter.value(ErlangSdkType.getInstance()));
      assertFalse(filter.value(JavaSdk.getInstance()));
    }
  }

  public void testSelectingSdkInPopupMakesModuleInheritProjectSdk() {
    SdkPopupRecorder popup = replaceSdkPopupFactory();
    SettingsRecorder settings = replaceShowSettingsUtil();
    getSetupSdkLabel(createPanel(myFixture.configureByText("a.erl", "-module(a).\n"))).doClick();
    if (ErlangSystemUtil.isSmallIde()) {
      assertNull(popup.arg("onSdkSelected"));
      assertEquals(List.of(ErlangExternalToolsConfigurable.ERLANG_RELATED_TOOLS), settings.pages);
      return;
    }
    Consumer<Sdk> onSdkSelected = getOnSdkSelected(popup);
    Module module = getModule();
    ModuleRootManager rootManager = ModuleRootManager.getInstance(module);
    Sdk sdk = addMockSdk();
    boolean inherited = rootManager.isSdkInherited();
    Sdk original = rootManager.getSdk();
    try {
      ModuleRootModificationUtil.setModuleSdk(module, sdk);
      assertFalse(rootManager.isSdkInherited());
      onSdkSelected.accept(sdk);
      assertTrue("the module does not inherit the project SDK after an SDK was selected", rootManager.isSdkInherited());
    }
    finally {
      restoreModuleSdk(module, inherited, original);
    }
  }

  public void testBannerShownForFileOutsideModules() {
    PsiFile file = createFileOutsideModules();
    assertNull(ModuleUtilCore.findModuleForPsiElement(file));
    assertEquals(IdeDeprecatedMessagesBundle.message("project.sdk.not.defined"), createPanel(file).getText());
  }

  public void testSelectingSdkForFileOutsideModulesKeepsModuleSdk() {
    SdkPopupRecorder popup = replaceSdkPopupFactory();
    SettingsRecorder settings = replaceShowSettingsUtil();
    getSetupSdkLabel(createPanel(createFileOutsideModules())).doClick();
    if (ErlangSystemUtil.isSmallIde()) {
      assertNull(popup.arg("onSdkSelected"));
      assertEquals(List.of(ErlangExternalToolsConfigurable.ERLANG_RELATED_TOOLS), settings.pages);
      return;
    }
    Consumer<Sdk> onSdkSelected = getOnSdkSelected(popup);
    Module module = getModule();
    ModuleRootManager rootManager = ModuleRootManager.getInstance(module);
    Sdk sdk = addMockSdk();
    boolean inherited = rootManager.isSdkInherited();
    Sdk original = rootManager.getSdk();
    try {
      ModuleRootModificationUtil.setModuleSdk(module, sdk);
      onSdkSelected.accept(sdk);
      assertFalse("the SDK selected for a file outside the modules changed the SDK of a module", rootManager.isSdkInherited());
      assertSame(sdk, rootManager.getSdk());
    }
    finally {
      restoreModuleSdk(module, inherited, original);
    }
  }

  // small IDEs keep the Erlang SDK in their own setting, so the module SDK does not matter there
  public void testNoBannerWithModuleSdk() {
    Module module = getModule();
    ModuleRootManager rootManager = ModuleRootManager.getInstance(module);
    Sdk sdk = addMockSdk();
    boolean inherited = rootManager.isSdkInherited();
    Sdk original = rootManager.getSdk();
    try {
      ModuleRootModificationUtil.setModuleSdk(module, sdk);
      VirtualFile file = myFixture.configureByText("a.erl", "-module(a).\n").getVirtualFile();
      Object banner = collectNotificationData(file);
      if (ErlangSystemUtil.isSmallIde()) {
        assertNotNull("no 'Project SDK is not defined' banner in a small IDE without an Erlang SDK", banner);
      }
      else {
        assertNull("a 'Project SDK is not defined' banner for an .erl file of a module with an Erlang SDK", banner);
      }
    }
    finally {
      restoreModuleSdk(module, inherited, original);
    }
  }

  // a file over the code insight size limit is plain text, not Erlang
  public void testNoBannerForFileTooLargeForCodeInsight() {
    String text = "-module(big).\n" + "%".repeat(FileSizeLimit.getIntellisenseLimit("erl"));
    PsiFile file = myFixture.addFileToProject("big.erl", text);
    assertSame(ErlangFileType.MODULE, file.getVirtualFile().getFileType());
    assertNotSame(ErlangLanguage.INSTANCE, file.getLanguage());
    assertNull("a 'Project SDK is not defined' banner for an .erl file too large for code insight",
               collectNotificationData(file.getVirtualFile()));
  }

  @NotNull
  private PsiFile createFileOutsideModules() {
    LightVirtualFile file = new LightVirtualFile("light.erl", ErlangFileType.MODULE, "-module(light).\n");
    PsiFile psiFile = PsiManager.getInstance(getProject()).findFile(file);
    assertNotNull(psiFile);
    return psiFile;
  }

  @NotNull
  private EditorNotificationPanel createPanel(@NotNull PsiFile file) {
    Object data = collectNotificationData(file.getVirtualFile());
    assertNotNull("no 'Project SDK is not defined' banner for " + file.getName(), data);
    @SuppressWarnings("unchecked")
    Function<FileEditor, ? extends JComponent> panelFactory = (Function<FileEditor, ? extends JComponent>)data;
    FileEditor[] editors = FileEditorManager.getInstance(getProject()).openFile(file.getVirtualFile(), false);
    assertTrue(editors.length > 0);
    JComponent panel = panelFactory.apply(editors[0]);
    assertInstanceOf(panel, EditorNotificationPanel.class);
    return (EditorNotificationPanel)panel;
  }

  @NotNull
  private static HyperlinkLabel getSetupSdkLabel(@NotNull EditorNotificationPanel panel) {
    List<HyperlinkLabel> labels = UIUtil.findComponentsOfType(panel, HyperlinkLabel.class);
    assertSize(1, labels);
    return labels.get(0);
  }

  @NotNull
  private static Consumer<Sdk> getOnSdkSelected(@NotNull SdkPopupRecorder popup) {
    @SuppressWarnings("unchecked")
    Consumer<Sdk> onSdkSelected = (Consumer<Sdk>)popup.arg("onSdkSelected");
    assertNotNull("the SDK popup has no callback for the selected SDK", onSdkSelected);
    return onSdkSelected;
  }

  @NotNull
  private static Sdk addMockSdk() {
    Sdk sdk = ErlangSdkType.createMockSdk("testData/mockSdk-R15B02/", ErlangSdkRelease.V_R15B02);
    ApplicationManager.getApplication().runWriteAction(() -> ProjectJdkTable.getInstance().addJdk(sdk));
    return sdk;
  }

  private static void restoreModuleSdk(@NotNull Module module, boolean inherited, @Nullable Sdk original) {
    if (inherited) {
      ModuleRootModificationUtil.setSdkInherited(module);
    }
    else {
      ModuleRootModificationUtil.setModuleSdk(module, original);
    }
  }

  @NotNull
  private SdkPopupRecorder replaceSdkPopupFactory() {
    SdkPopupRecorder recorder = new SdkPopupRecorder();
    ServiceContainerUtil.replaceService(ApplicationManager.getApplication(), SdkPopupFactory.class, recorder.factory(),
                                        getTestRootDisposable());
    return recorder;
  }

  @NotNull
  private SettingsRecorder replaceShowSettingsUtil() {
    SettingsRecorder recorder = new SettingsRecorder();
    ServiceContainerUtil.replaceService(ApplicationManager.getApplication(), ShowSettingsUtil.class, recorder,
                                        getTestRootDisposable());
    return recorder;
  }

  private static final class SettingsRecorder extends ShowSettingsUtilImpl {
    private final List<String> pages = new ArrayList<>();
    private Project project;

    @Override
    public void showSettingsDialog(@Nullable Project project, @NotNull String nameToSelect) {
      this.project = project;
      pages.add(nameToSelect);
    }
  }

  // records what the provider sets on the SDK popup instead of showing it
  private static final class SdkPopupRecorder {
    private final Map<String, Object> builderCalls = new HashMap<>();
    private Project shownIn;

    @Nullable
    Object arg(@NotNull String builderMethod) {
      return builderCalls.get(builderMethod);
    }

    @NotNull
    SdkPopupFactory factory() {
      return proxy(SdkPopupFactory.class, (proxy, method, args) -> method.getName().equals("createBuilder") ? builder() : null);
    }

    @NotNull
    private SdkPopupBuilder builder() {
      return proxy(SdkPopupBuilder.class, (proxy, method, args) -> {
        if (method.getName().equals("buildPopup")) return popup();
        builderCalls.put(method.getName(), args == null || args.length == 0 ? null : args[0]);
        return method.getReturnType().isInstance(proxy) ? proxy : null;
      });
    }

    @NotNull
    private SdkPopup popup() {
      return proxy(SdkPopup.class, (proxy, method, args) -> {
        if (method.getName().equals("showCenteredInCurrentWindow")) shownIn = (Project)args[0];
        return null;
      });
    }

    @SuppressWarnings("unchecked")
    @NotNull
    private static <T> T proxy(@NotNull Class<T> type, @NotNull InvocationHandler handler) {
      return (T)Proxy.newProxyInstance(type.getClassLoader(), new Class<?>[]{type}, (proxy, method, args) -> {
        if (method.getDeclaringClass() == Object.class) {
          return switch (method.getName()) {
            case "equals" -> proxy == args[0];
            case "hashCode" -> System.identityHashCode(proxy);
            default -> type.getSimpleName() + " recorder";
          };
        }
        Object result = handler.invoke(proxy, method, args);
        Class<?> returnType = method.getReturnType();
        return result == null && returnType.isPrimitive() && returnType != void.class ? Array.get(Array.newInstance(returnType, 1), 0) : result;
      });
    }
  }
}
