package org.intellij.erlang.inspection;

import com.intellij.codeInsight.daemon.HighlightDisplayKey;
import com.intellij.codeInsight.intention.IntentionAction;
import com.intellij.openapi.module.Module;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.profile.codeInspection.InspectionProjectProfileManager;
import com.intellij.testFramework.PsiTestUtil;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.module.ErlangModuleType;
import org.intellij.erlang.roots.ErlangIncludeDirectoryUtil;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

public class ErlangIncludeDirectoriesInspectionTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected String getTestDataPath() {
    return "testData/inspections/includeDirectories/";
  }

  @Override
  protected void setUp() throws Exception {
    super.setUp();
    myFixture.enableInspections(ErlangIncludeDirectoriesInspection.class);
  }

  public void testDismissPreviewHasNoSideEffect() {
    IntentionAction dismiss = findFix("Dismiss");

    myFixture.getIntentionPreviewText(dismiss);

    HighlightDisplayKey key = HighlightDisplayKey.find("ErlangIncludeDirectories");
    assertNotNull(key);
    assertTrue("the preview of Dismiss must not disable the inspection",
               InspectionProjectProfileManager.getInstance(getProject()).getCurrentProfile().isToolEnabled(key, myFixture.getFile()));
  }

  public void testMarkFoldersPreviewHasNoSideEffect() {
    Module module = getModule();
    String oldType = module.getModuleTypeName();
    module.setModuleType(ErlangModuleType.getInstance().getId());
    try {
      IntentionAction markFolders = findFix("Mark folders");

      myFixture.getIntentionPreviewText(markFolders);

      assertEmpty("the preview of Mark folders must not mark include directories",
                  ErlangIncludeDirectoryUtil.getIncludeDirectories(module));
    }
    finally {
      module.setModuleType(oldType);
    }
  }

  public void testMarkFoldersMarksIncludeDirectory() {
    Module module = getModule();
    String oldType = module.getModuleTypeName();
    module.setModuleType(ErlangModuleType.getInstance().getId());
    try {
      myFixture.launchAction(findFix("Mark folders"));

      VirtualFile include = myFixture.findFileInTempDir("include");
      assertSameElements(ErlangIncludeDirectoryUtil.getIncludeDirectories(module), include);
      PsiTestUtil.removeSourceRoot(module, include);
    }
    finally {
      module.setModuleType(oldType);
    }
  }

  private IntentionAction findFix(String name) {
    myFixture.copyFileToProject("include/a.hrl");
    myFixture.configureByFile("a.erl");
    myFixture.doHighlighting();
    IntentionAction fix = ContainerUtil.find(myFixture.getAllQuickFixes(), action -> name.equals(action.getText()));
    assertNotNull("the warning about include folders should offer " + name, fix);
    return fix;
  }
}
