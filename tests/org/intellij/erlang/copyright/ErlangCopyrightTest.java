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

package org.intellij.erlang.copyright;

import com.intellij.copyright.CopyrightManager;
import com.intellij.openapi.fileTypes.FileType;
import com.intellij.openapi.fileTypes.LanguageFileType;
import com.intellij.openapi.options.Configurable;
import com.intellij.psi.PsiFile;
import com.intellij.psi.util.PsiTreeUtil;
import com.maddyhome.idea.copyright.CopyrightProfile;
import com.maddyhome.idea.copyright.options.LanguageOptions;
import com.maddyhome.idea.copyright.psi.UpdateCopyright;
import com.maddyhome.idea.copyright.psi.UpdateCopyrightFactory;
import com.maddyhome.idea.copyright.ui.FileTypeCopyrightConfigurableFactory;
import com.maddyhome.idea.copyright.ui.TemplateCommentPanel;
import com.maddyhome.idea.copyright.util.FileTypeUtil;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.ErlangLanguage;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;

public class ErlangCopyrightTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private static final String NOTICE = "Copyright test notice";

  // Settings | Editor | Copyright | Formatting builds one entry per supported file type; #951
  public void testFormattingEntriesHaveDistinctNames() {
    TemplateCommentPanel mainPanel = new TemplateCommentPanel(null, null, getProject());
    List<String> names = new ArrayList<>();
    for (FileType fileType : FileTypeUtil.getSupportedTypes()) {
      if (!(fileType instanceof LanguageFileType languageFileType) ||
          !languageFileType.getLanguage().isKindOf(ErlangLanguage.INSTANCE)) {
        continue;
      }
      Configurable configurable = FileTypeCopyrightConfigurableFactory.createFileTypeConfigurable(getProject(), fileType, mainPanel);
      names.add(configurable.getDisplayName());
      configurable.disposeUIResources();
    }
    mainPanel.disposeUIResources();
    assertContainsElements(names, "Erlang");
    assertEquals("Formatting entries of the Erlang file types: " + names, names.size(), new HashSet<>(names).size());
  }

  public void testModule()  { doUpdateTest("foo.erl", ErlangFileType.MODULE, "-module(foo).\n"); }
  public void testHeader()  { doUpdateTest("foo.hrl", ErlangFileType.HEADER, "-define(FOO, 1).\n"); }
  public void testAppSrc()  { doUpdateTest("foo.app.src", ErlangFileType.APP, "{application, foo, []}.\n"); }
  public void testApp()     { doUpdateTest("foo.app", ErlangFileType.APP, "{application, foo, []}.\n"); }
  public void testConfig()  { doUpdateTest("sys.config", ErlangFileType.TERMS, "[{foo, []}].\n"); }

  public void testModuleWithShebang() {
    String shebang = "#!/usr/bin/env escript\n";
    String body = "main(_) -> ok.\n";
    String result = runUpdate("foo.erl", ErlangFileType.MODULE, shebang + body);
    assertTrue(result, result.startsWith(shebang));
    assertTrue(result, result.contains(NOTICE));
    assertTrue(result, result.endsWith(body));
    assertFalse(result, PsiTreeUtil.hasErrorElements(myFixture.getFile()));
  }

  public void testModuleWithShebangAndExistingCopyright() {
    String shebang = "#!/usr/bin/env escript\n";
    String body = "main(_) -> ok.\n";
    String existing = shebang + "\n%% Copyright old notice\n\n" + body;

    String updated = runUpdate("foo.erl", ErlangFileType.MODULE, existing, NOTICE);
    assertTrue(updated, updated.startsWith(shebang));
    assertTrue(updated, updated.contains(NOTICE));
    assertFalse(updated, updated.contains("Copyright old notice"));
    assertTrue(updated, updated.endsWith(body));
    assertFalse(updated, PsiTreeUtil.hasErrorElements(myFixture.getFile()));

    String secondRun = runUpdate("foo.erl", ErlangFileType.MODULE, updated, NOTICE);
    assertTrue(secondRun, secondRun.startsWith(shebang));
    assertTrue(secondRun, secondRun.contains(NOTICE));
    assertTrue(secondRun, secondRun.endsWith(body));
    assertFalse(secondRun, PsiTreeUtil.hasErrorElements(myFixture.getFile()));
  }

  public void testModuleWithShebangOnly() {
    String shebang = "#!/usr/bin/env escript";

    String noNewline = runUpdate("foo.erl", ErlangFileType.MODULE, shebang);
    assertTrue(noNewline, noNewline.startsWith(shebang + "\n"));
    assertTrue(noNewline, noNewline.contains(NOTICE));
    assertFalse(noNewline, PsiTreeUtil.hasErrorElements(myFixture.getFile()));

    String oneNewline = runUpdate("foo.erl", ErlangFileType.MODULE, shebang + "\n");
    assertTrue(oneNewline, oneNewline.startsWith(shebang + "\n"));
    assertTrue(oneNewline, oneNewline.contains(NOTICE));
    assertFalse(oneNewline, PsiTreeUtil.hasErrorElements(myFixture.getFile()));

    String twoNewlines = runUpdate("foo.erl", ErlangFileType.MODULE, shebang + "\n\n");
    assertTrue(twoNewlines, twoNewlines.startsWith(shebang + "\n\n"));
    assertTrue(twoNewlines, twoNewlines.contains(NOTICE));
    assertFalse(twoNewlines, PsiTreeUtil.hasErrorElements(myFixture.getFile()));
  }

  public void testModuleWithShebangOnlyAddBlankBefore() {
    String shebang = "#!/usr/bin/env escript";
    LanguageOptions original = CopyrightManager.getInstance(getProject()).getOptions().getOptions(ErlangFileType.MODULE.getName());
    LanguageOptions custom = new LanguageOptions();
    custom.setFileTypeOverride(LanguageOptions.USE_TEXT);
    custom.setAddBlankBefore(true);
    CopyrightManager.getInstance(getProject()).getOptions().setOptions(ErlangFileType.MODULE.getName(), custom);
    try {
      String result = runUpdate("foo.erl", ErlangFileType.MODULE, shebang + "\n");
      assertTrue(result, result.startsWith(shebang + "\n\n\n%%"));
      assertTrue(result, result.contains(NOTICE));
      assertFalse(result, PsiTreeUtil.hasErrorElements(myFixture.getFile()));
    }
    finally {
      CopyrightManager.getInstance(getProject()).getOptions().setOptions(ErlangFileType.MODULE.getName(), original);
    }
  }

  public void testModuleWithShebangAndLeadingComments() {
    String shebang = "#!/usr/bin/env escript\n";
    String comment = "%% leading comment\n";
    String body = "main(_) -> ok.\n";

    String before = runUpdate("foo.erl", ErlangFileType.MODULE, shebang + comment + body);
    assertTrue(before, before.startsWith(shebang));
    assertTrue(before, before.contains(NOTICE));
    assertTrue(before, before.contains(comment));
    assertTrue(before, before.endsWith(body));
    assertFalse(before, PsiTreeUtil.hasErrorElements(myFixture.getFile()));

    LanguageOptions original = CopyrightManager.getInstance(getProject()).getOptions().getOptions(ErlangFileType.MODULE.getName());
    LanguageOptions custom = new LanguageOptions();
    custom.setFileTypeOverride(LanguageOptions.USE_TEXT);
    custom.setRelativeBefore(false);
    CopyrightManager.getInstance(getProject()).getOptions().setOptions(ErlangFileType.MODULE.getName(), custom);
    try {
      String afterWithBody = runUpdate("foo.erl", ErlangFileType.MODULE, shebang + comment + body);
      assertTrue(afterWithBody, afterWithBody.startsWith(shebang + comment));
      assertTrue(afterWithBody, afterWithBody.contains(NOTICE));
      assertTrue(afterWithBody, afterWithBody.endsWith(body));
      assertFalse(afterWithBody, PsiTreeUtil.hasErrorElements(myFixture.getFile()));

      String afterCommentOnly = runUpdate("foo.erl", ErlangFileType.MODULE, shebang + comment);
      assertTrue(afterCommentOnly, afterCommentOnly.startsWith(shebang + comment));
      assertTrue(afterCommentOnly, afterCommentOnly.contains(NOTICE));
      assertFalse(afterCommentOnly, PsiTreeUtil.hasErrorElements(myFixture.getFile()));
    }
    finally {
      CopyrightManager.getInstance(getProject()).getOptions().setOptions(ErlangFileType.MODULE.getName(), original);
    }
  }

  private void doUpdateTest(String fileName, FileType expectedType, String text) {
    String result = runUpdate(fileName, expectedType, text);
    assertTrue(result, result.startsWith("%%"));
    assertTrue(result, result.contains(NOTICE));
    assertTrue(result, result.endsWith(text));
  }

  private String runUpdate(String fileName, FileType expectedType, String text) {
    return runUpdate(fileName, expectedType, text, NOTICE);
  }

  private String runUpdate(String fileName, FileType expectedType, String text, String notice) {
    PsiFile file = myFixture.configureByText(fileName, text);
    assertSame(expectedType, file.getVirtualFile().getFileType());
    assertTrue(FileTypeUtil.isSupportedFile(file));

    CopyrightProfile profile = new CopyrightProfile("test");
    profile.setNotice(notice);
    UpdateCopyright update = UpdateCopyrightFactory.createUpdateCopyright(getProject(), getModule(), file, profile);
    assertNotNull("No copyright updater for " + fileName, update);
    update.prepare();
    try {
      update.complete();
    }
    catch (Exception e) {
      throw new RuntimeException(e);
    }

    return myFixture.getEditor().getDocument().getText();
  }
}
