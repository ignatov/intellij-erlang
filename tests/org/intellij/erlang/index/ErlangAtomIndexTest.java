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

package org.intellij.erlang.index;

import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.search.GlobalSearchScope;
import com.intellij.psi.search.ProjectScope;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.Collection;
import java.util.List;

// #1970: the names of the atom index are limited to the given scope, which the second Basic completion sets to the module
public class ErlangAtomIndexTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  public void testNamesAreLimitedToTheScope() {
    VirtualFile a = myFixture.addFileToProject("a.erl", "-module(a).\nf() -> only_in_a.\n").getVirtualFile();
    myFixture.addFileToProject("b.erl", "-module(b).\nf() -> only_in_b.\n");
    Collection<String> names = ErlangAtomIndex.getNames(getProject(), GlobalSearchScope.fileScope(getProject(), a));
    assertTrue(names.toString(), names.contains("only_in_a"));
    assertFalse(names.toString(), names.contains("only_in_b"));
  }

  public void testProjectScopeKeepsNamesOfEveryFile() {
    myFixture.addFileToProject("a.erl", "-module(a).\nf() -> only_in_a.\n");
    myFixture.addFileToProject("b.erl", "-module(b).\nf() -> only_in_b.\n");
    Collection<String> names = ErlangAtomIndex.getNames(getProject(), ProjectScope.getProjectScope(getProject()));
    assertTrue(names.toString(), names.containsAll(List.of("only_in_a", "only_in_b")));
  }
}
