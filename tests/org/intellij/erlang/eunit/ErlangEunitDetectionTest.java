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

package org.intellij.erlang.eunit;

import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.PsiManager;
import com.intellij.psi.impl.source.PsiFileImpl;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

public class ErlangEunitDetectionTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected String getTestDataPath() {
    return "testData/eunit/detection/";
  }

  public void testDirectInclusion() {
    myFixture.configureByFile("direct-inclusion.erl");
    doEunitDetectionTest();
  }

  public void testIndirectInclusion() {
    myFixture.configureByFiles("indirect-inclusion.erl", "include-eunit.hrl");
    doEunitDetectionTest();
  }

  public void testEunitIsNotTheFirstIncludeLib() {
    myFixture.configureByFile("eunit_not_first_include_lib_tests.erl");
    doEunitDetectionTest();
  }

  public void testIndirectInclusionEunitIsNotTheFirstIncludeLib() {
    myFixture.configureByFiles("indirect-inclusion-not-first.erl", "include-eunit-not-first.hrl");
    doEunitDetectionTest();
  }

  public void testEunitHrlIncludedWithInclude() {
    myFixture.configureByFiles("include_eunit_hrl_tests.erl", "eunit.hrl");
    doEunitDetectionTest();
  }

  public void testOwnEunitHrlWithoutAutoexportIsNotEunit() {
    myFixture.configureByFiles("own/own_eunit_hrl_tests.erl", "own/eunit.hrl");
    assertFalse(ErlangPsiImplUtil.isEunitImported((ErlangFile) myFixture.getFile()));
  }

  public void testEunitNoAutoIsNotEunit() { // issue 1775
    myFixture.configureByFile("eunit_noauto_tests.erl");
    assertFalse(ErlangPsiImplUtil.isEunitImported((ErlangFile) myFixture.getFile()));
  }

  public void testNoTestIsNotEunit() { // issue 1775
    myFixture.configureByFile("eunit_notest_tests.erl");
    assertFalse(ErlangPsiImplUtil.isEunitImported((ErlangFile) myFixture.getFile()));
  }

  public void testNoTestOverriddenByTestIsEunit() { // issue 1775
    myFixture.configureByFile("eunit_notest_with_test_tests.erl");
    doEunitDetectionTest();
  }

  public void testEunitNoAutoUndefinedIsEunit() { // issue 1775
    myFixture.configureByFile("eunit_noauto_undef_tests.erl");
    doEunitDetectionTest();
  }

  public void testEunitNoAutoBeforeIncludeIsNotEunit() { // issue 1775
    myFixture.configureByFiles("include_eunit_hrl_noauto_tests.erl", "eunit.hrl");
    assertFalse(ErlangPsiImplUtil.isEunitImported((ErlangFile) myFixture.getFile()));
  }

  public void testEunitNoAutoWithExportedTestIsEunit() { // issue 1775: EUnit runs tests exported by hand
    myFixture.configureByFile("eunit_noauto_exported_tests.erl");
    doEunitDetectionTest();
  }

  public void testEunitNoAutoWithExportAllIsEunit() { // issue 1775
    myFixture.configureByFile("eunit_noauto_export_all_tests.erl");
    doEunitDetectionTest();
  }

  public void testNoTestBeforeIncludeIsNotEunit() { // issue 1775: the header applies eunit_striptests
    myFixture.configureByFiles("include_eunit_hrl_notest_tests.erl", "eunit.hrl");
    assertFalse(ErlangPsiImplUtil.isEunitImported((ErlangFile) myFixture.getFile()));
  }

  public void testNoTestWithExplicitAutoexportIsEunit() { // issue 1775
    myFixture.configureByFile("notest_explicit_autoexport_tests.erl");
    doEunitDetectionTest();
  }

  public void testIncludeInIfdefTestIsEunit() { // issue 1775: TEST may come from -DTEST
    myFixture.configureByFile("ifdef_test_include_tests.erl");
    doEunitDetectionTest();
  }

  public void testTestFileDetectionDoesNotLoadUnopenedFiles() { // issue 1775
    VirtualFile module = myFixture.copyFileToProject("unopened/q_tests.erl", "q_tests.erl");
    VirtualFile header = myFixture.copyFileToProject("unopened/h.hrl", "h.hrl");
    PsiManager manager = PsiManager.getInstance(getProject());
    PsiFileImpl moduleFile = (PsiFileImpl) manager.findFile(module);
    PsiFileImpl headerFile = (PsiFileImpl) manager.findFile(header);
    assertTrue(ErlangPsiImplUtil.isEunitTestFile((ErlangFile) moduleFile));
    assertFalse(moduleFile.isContentsLoaded());
    assertFalse(headerFile.isContentsLoaded());
  }

  public void testNoEunitInclusion() {
    myFixture.configureByFile("no-eunit.erl");
    assertFalse(ErlangPsiImplUtil.isEunitImported((ErlangFile) myFixture.getFile()));
  }

  private void doEunitDetectionTest() {
    assertTrue(ErlangPsiImplUtil.isEunitImported((ErlangFile) myFixture.getFile()));
  }
}
