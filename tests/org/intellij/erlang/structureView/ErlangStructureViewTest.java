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

package org.intellij.erlang.structureView;

import com.intellij.ide.structureView.newStructureView.StructureViewComponent;
import com.intellij.ide.util.treeView.smartTree.TreeElement;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.util.Disposer;
import com.intellij.psi.PsiElement;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.testFramework.PlatformTestUtil;
import com.intellij.ui.icons.RowIcon;
import com.intellij.util.PlatformIcons;
import org.intellij.erlang.ErlangFileType;
import org.intellij.erlang.ErlangStructureViewFactory;
import org.intellij.erlang.icons.ErlangIcons;
import org.intellij.erlang.psi.ErlangAttribute;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.ErlangModule;
import org.intellij.erlang.psi.ErlangQVar;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import javax.swing.*;
import javax.swing.tree.TreePath;
import java.util.ArrayList;
import java.util.List;

public class ErlangStructureViewTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  public void testAutoscrollFromSourceSingleClauseFunction() {
    myFixture.configureByText(ErlangFileType.MODULE, """
      -module(m).
      foo() -> ok.
      bar(X) -> <caret>X + 1.
      """);
    doTest(findFunction("bar"));
  }

  public void testAutoscrollFromSourceMultiClauseFunction() {
    myFixture.configureByText(ErlangFileType.MODULE, """
      -module(m).
      foo() -> ok.
      bar(0) -> zero;
      bar(X) -> <caret>X + 1.
      """);
    doTest(findFunction("bar").getFunctionClauseList().get(1));
  }

  public void testFileChildren() {
    ErlangFile file = configureServerModule();
    ErlangStructureViewFactory.Model model = new ErlangStructureViewFactory.Model(file, myFixture.getEditor());
    try {
      TreeElement[] children = model.getRoot().getChildren();
      List<String> texts = new ArrayList<>();
      for (TreeElement child : children) {
        texts.add(child.getPresentation().getPresentableText());
      }
      assertEquals(List.of("LIMIT", "state", "pair/2", "init/1", "handle_call/3", "handle_cast/2", "len/1", "helper/1"), texts);
      assertSame(ErlangIcons.MACROS, children[0].getPresentation().getIcon(false));
      assertSame(ErlangIcons.RECORD, children[1].getPresentation().getIcon(false));
      assertSame(ErlangIcons.TYPE, children[2].getPresentation().getIcon(false));
      assertFunctionIcon(PlatformIcons.PUBLIC_ICON, children[3].getPresentation().getIcon(false));
      assertFunctionIcon(PlatformIcons.PRIVATE_ICON, children[7].getPresentation().getIcon(false));
      assertEquals("pair", ((ErlangStructureViewFactory.Element) children[2]).getName());
      assertEquals("helper", ((ErlangStructureViewFactory.Element) children[7]).getName());
      assertNull(((ErlangStructureViewFactory.Element) model.getRoot()).getName());
      assertEquals("m.erl", model.getRoot().getPresentation().getPresentableText());
    }
    finally {
      Disposer.dispose(model);
    }
  }

  public void testMultiClauseFunctionChildren() {
    ErlangFile file = configureServerModule();
    TreeElement[] clauses = new ErlangStructureViewFactory.Element(findFunction("len")).getChildren();
    assertEquals(2, clauses.length);
    assertEquals("len([])", clauses[0].getPresentation().getPresentableText());
    assertEquals("len([_ | T]) when is_list(T)", clauses[1].getPresentation().getPresentableText());
    assertSame(ErlangIcons.FUNCTION_CLAUSE, clauses[1].getPresentation().getIcon(false));
    assertNull(((ErlangStructureViewFactory.Element) clauses[1]).getName());
    assertEmpty(new ErlangStructureViewFactory.Element(findFunction("helper")).getChildren());
    assertEmpty(new ErlangStructureViewFactory.Element(file.getModule()).getChildren());
  }

  public void testModuleElement() {
    ErlangFile file = configureServerModule();
    ErlangModule module = file.getModule();
    assertNotNull(module);
    ErlangStructureViewFactory.Element element = new ErlangStructureViewFactory.Element(module);
    assertEquals("m", element.getPresentableText());
    assertEquals("m", element.getName());
    assertSame(ErlangIcons.OTP_GEN_SERVER, element.getIcon(false));
  }

  public void testAttributeElement() {
    ErlangFile file = configureServerModule();
    ErlangAttribute attribute = PsiTreeUtil.findChildOfType(file, ErlangAttribute.class);
    assertNotNull(attribute);
    ErlangStructureViewFactory.Element element = new ErlangStructureViewFactory.Element(attribute);
    assertSame(ErlangIcons.ATTRIBUTE, element.getIcon(false));
    assertNull(element.getName());
    try {
      element.getPresentableText();
      fail("AssertionError expected");
    }
    catch (AssertionError e) {
      assertEquals(attribute.getClass().getName(), e.getMessage());
    }
  }

  public void testVariableElement() {
    ErlangFile file = configureServerModule();
    ErlangQVar variable = PsiTreeUtil.findChildOfType(findFunction("helper"), ErlangQVar.class);
    assertNotNull(variable);
    ErlangStructureViewFactory.Element element = new ErlangStructureViewFactory.Element(variable);
    assertEquals("X", element.getPresentableText());
    assertEquals("X", element.getName());
    Icon icon = element.getIcon(false);
    assertInstanceOf(icon, RowIcon.class);
    assertSame(ErlangIcons.VARIABLE, ((RowIcon) icon).getIcon(0));
  }

  public void testInvalidElementHasNoIcon() {
    configureServerModule();
    ErlangFunction helper = findFunction("helper");
    ErlangStructureViewFactory.Element element = new ErlangStructureViewFactory.Element(helper);
    WriteCommandAction.runWriteCommandAction(getProject(), () -> helper.delete());
    assertFalse(helper.isValid());
    assertNull(element.getIcon(false));
  }

  public void testNavigate() {
    configureServerModule();
    ErlangFunction helper = findFunction("helper");
    ErlangStructureViewFactory.Element element = new ErlangStructureViewFactory.Element(helper);
    assertTrue(element.canNavigate());
    assertTrue(element.canNavigateToSource());
    assertEquals(0, myFixture.getCaretOffset());
    element.navigate(true);
    assertEquals(helper.getTextOffset(), myFixture.getEditor().getCaretModel().getOffset());
  }

  private ErlangFile configureServerModule() {
    return (ErlangFile) myFixture.configureByText("m.erl", """
      -module(m).
      -behaviour(gen_server).
      -export([init/1, handle_call/3, handle_cast/2, len/1]).
      -compile({nowarn_unused_function, [helper/1]}).
      -define(LIMIT, 10).
      -record(state, {count = 0}).
      -type pair(A, B) :: {A, B}.
      -export_type([pair/2]).
      init(_) -> {ok, #state{}}.
      handle_call(_, _, S) -> {reply, ?LIMIT, S}.
      handle_cast(_, S) -> {noreply, S}.
      len([]) -> 0;
      len([_ | T]) when is_list(T) -> 1 + len(T).
      helper(X) -> X.
      """);
  }

  private static void assertFunctionIcon(Icon visibility, Icon icon) {
    assertInstanceOf(icon, RowIcon.class);
    assertSame(ErlangIcons.FUNCTION, ((RowIcon) icon).getIcon(0));
    assertSame(visibility, ((RowIcon) icon).getIcon(1));
  }

  private ErlangFunction findFunction(String name) {
    for (ErlangFunction function : PsiTreeUtil.findChildrenOfType(myFixture.getFile(), ErlangFunction.class)) {
      if (name.equals(function.getName())) return function;
    }
    throw new AssertionError("No function " + name);
  }

  private void doTest(PsiElement expected) {
    myFixture.testStructureView(component -> {
      Object current = component.getTreeModel().getCurrentEditorElement();
      assertEquals(expected, current);
      PlatformTestUtil.expandAll(component.getTree());
      TreePath path = PlatformTestUtil.waitForPromise(component.select(current, false));
      assertNotNull(path);
      assertEquals(expected, StructureViewComponent.unwrapValue(path.getLastPathComponent()));
    });
  }
}
