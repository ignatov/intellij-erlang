/*
 * Copyright 2012-2027 Sergey Ignatov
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

package org.intellij.erlang.psi.impl;

import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.lang.reflect.Proxy;
import java.util.concurrent.atomic.AtomicReference;

public class ResolveUtilTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  // #2459: ResolveUtil.treeWalkUp must stop at PsiFile and not ascend into PsiDirectory (FileManagerImpl.findDirectory)
  public void testTreeWalkUpStopsAtPsiFile() {
    PsiFile realFile = myFixture.addFileToProject("sub/m.erl", """
      -module(m).
      -export([f/1]).
      f(X) -> X.
      """);

    AtomicReference<PsiElement> parentAboveFile = new AtomicReference<>();
    PsiFile fileProxy = (PsiFile) Proxy.newProxyInstance(
      PsiFile.class.getClassLoader(),
      new Class<?>[]{PsiFile.class},
      (proxy, method, args) -> {
        if ("getParent".equals(method.getName()) && (args == null || args.length == 0)) {
          PsiElement parent = realFile.getParent();
          parentAboveFile.set(parent);
          return parent;
        }
        return method.invoke(realFile, args);
      });

    PsiElement place = (PsiElement) Proxy.newProxyInstance(
      PsiElement.class.getClassLoader(),
      new Class<?>[]{PsiElement.class},
      (proxy, method, args) -> {
        if ("getParent".equals(method.getName()) && (args == null || args.length == 0)) {
          return fileProxy;
        }
        if ("equals".equals(method.getName()) && args != null && args.length == 1) {
          return proxy == args[0];
        }
        if ("hashCode".equals(method.getName()) && (args == null || args.length == 0)) {
          return System.identityHashCode(proxy);
        }
        if ("toString".equals(method.getName()) && (args == null || args.length == 0)) {
          return "placeInFile";
        }
        throw new UnsupportedOperationException(method.toString());
      });

    ResolveUtil.treeWalkUp(place, (element, state) -> true);
    assertNull("ResolveUtil.treeWalkUp must not ascend past PsiFile into " + parentAboveFile.get(), parentAboveFile.get());
  }
}
