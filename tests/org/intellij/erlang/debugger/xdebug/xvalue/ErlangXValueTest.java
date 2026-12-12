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

package org.intellij.erlang.debugger.xdebug.xvalue;

import com.ericsson.otp.erlang.*;
import com.intellij.openapi.editor.colors.TextAttributesKey;
import com.intellij.ui.SimpleTextAttributes;
import com.intellij.xdebugger.frame.*;
import com.intellij.xdebugger.frame.presentation.XValuePresentation;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import javax.swing.*;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

public class ErlangXValueTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  // #1309: the Variables view, a watch and a value hint all call computePresentation, a watch even on the debugger
  // server thread. A value that OtpErlangObject.toString() cannot print must be marked, not throw StackOverflowError.
  private static final int DEPTH = 1_000_000;

  public void testTooDeeplyNestedTupleIsMarked() {
    OtpErlangObject value = new OtpErlangAtom("nil");
    for (int i = 0; i < DEPTH; i++) {
      value = new OtpErlangTuple(new OtpErlangObject[]{new OtpErlangLong(1), value});
    }
    assertMarkedAsTooDeep(value);
  }

  public void testTooDeeplyNestedListIsMarked() {
    OtpErlangObject value = new OtpErlangList();
    for (int i = 0; i < DEPTH; i++) {
      value = new OtpErlangList(value);
    }
    assertMarkedAsTooDeep(value);
  }

  public void testTooDeeplyNestedMapIsMarked() {
    OtpErlangObject value = new OtpErlangAtom("nil");
    for (int i = 0; i < DEPTH; i++) {
      value = new OtpErlangMap(new OtpErlangObject[]{new OtpErlangLong(1)}, new OtpErlangObject[]{value});
    }
    assertMarkedAsTooDeep(value);
  }

  // #1859: a byte of a binary is unsigned in Erlang, so <<200, 255, 65>> has the elements 200, 255 and 65.
  public void testBinaryBytesAreShownUnsigned() {
    ChildrenNode node = new ChildrenNode();
    ErlangXValueFactory.create(new OtpErlangBinary(new byte[]{(byte) 200, (byte) 255, 65})).computeChildren(node);
    XValueChildrenList children = node.myChildren;
    assertNotNull(children);
    assertEquals(3, children.size());
    assertEquals("[1] = 200, [2] = 255, [3] = 65",
                 children.getName(0) + " = " + renderedValue(children.getValue(0)) + ", " +
                 children.getName(1) + " = " + renderedValue(children.getValue(1)) + ", " +
                 children.getName(2) + " = " + renderedValue(children.getValue(2)));
  }

  private static String renderedValue(XValue value) {
    PresentationNode node = new PresentationNode();
    value.computePresentation(node, XValuePlace.TREE);
    assertNotNull(node.myPresentation);
    StringBuilder text = new StringBuilder();
    node.myPresentation.renderValue(new XValuePresentation.XValueTextRenderer() {
      @Override public void renderValue(@NotNull String value) { text.append(value); }
      @Override public void renderStringValue(@NotNull String value) { text.append(value); }
      @Override public void renderNumericValue(@NotNull String value) { text.append(value); }
      @Override public void renderKeywordValue(@NotNull String value) { text.append(value); }
      @Override public void renderValue(@NotNull String value, @NotNull TextAttributesKey key) { text.append(value); }
      @Override public void renderStringValue(@NotNull String value, @Nullable String additionalSpecialCharsToHighlight, int maxLength) {
        text.append(value);
      }
      @Override public void renderComment(@NotNull String comment) { text.append(comment); }
      @Override public void renderSpecialSymbol(@NotNull String symbol) { text.append(symbol); }
      @Override public void renderError(@NotNull String error) { text.append(error); }
    });
    return text.toString();
  }

  private static class ChildrenNode implements XCompositeNode {
    private XValueChildrenList myChildren;

    @Override
    public void addChildren(@NotNull XValueChildrenList children, boolean last) {
      myChildren = children;
    }

    @Override
    public void tooManyChildren(int remaining) {
      fail("unexpected tooManyChildren");
    }

    @Override
    public void setAlreadySorted(boolean alreadySorted) {
    }

    @Override
    public void setErrorMessage(@NotNull String errorMessage) {
      fail(errorMessage);
    }

    @Override
    public void setErrorMessage(@NotNull String errorMessage, @Nullable XDebuggerTreeNodeHyperlink link) {
      fail(errorMessage);
    }

    @Override
    public void setMessage(@NotNull String message, @Nullable Icon icon, @NotNull SimpleTextAttributes attributes,
                           @Nullable XDebuggerTreeNodeHyperlink link) {
    }
  }

  private static class PresentationNode implements XValueNode {
    private XValuePresentation myPresentation;

    @Override
    public void setPresentation(@Nullable Icon icon, @Nullable String type, @NotNull String value, boolean hasChildren) {
      fail("unexpected plain presentation: " + value);
    }

    @Override
    public void setPresentation(@Nullable Icon icon, @NotNull XValuePresentation presentation, boolean hasChildren) {
      myPresentation = presentation;
    }

    @Override
    public void setFullValueEvaluator(@NotNull XFullValueEvaluator fullValueEvaluator) {
    }
  }

  // #1861: Inspect shows the value of an expanded variable in a second tree node, which calls computeChildren again.
  public void testChildrenAreComputedForASecondNode() {
    OtpErlangList list = new OtpErlangList(new OtpErlangObject[]{
      new OtpErlangLong(1), new OtpErlangLong(2), new OtpErlangLong(3)});
    XValue value = ErlangXValueFactory.create(list);
    ChildrenRecordingNode first = new ChildrenRecordingNode();
    value.computeChildren(first);
    assertEquals(Arrays.asList("[1]", "[2]", "[3]"), first.myNames);
    ChildrenRecordingNode second = new ChildrenRecordingNode();
    value.computeChildren(second);
    assertEquals(Arrays.asList("[1]", "[2]", "[3]"), second.myNames);
    assertTrue(second.myLast);
  }

  public void testSecondNodeOfALongListStartsAtTheFirstElement() {
    OtpErlangObject[] elements = new OtpErlangObject[150];
    for (int i = 0; i < elements.length; i++) {
      elements[i] = new OtpErlangLong(i);
    }
    XValue value = ErlangXValueFactory.create(new OtpErlangList(elements));
    value.computeChildren(new ChildrenRecordingNode());
    ChildrenRecordingNode second = new ChildrenRecordingNode();
    value.computeChildren(second);
    assertEquals(XCompositeNode.MAX_CHILDREN_TO_SHOW, second.myNames.size());
    assertEquals("[1]", second.myNames.get(0));
  }

  public void testMoreElementsOfALongListArePagedPerNode() {
    OtpErlangObject[] elements = new OtpErlangObject[250];
    for (int i = 0; i < elements.length; i++) {
      elements[i] = new OtpErlangLong(i);
    }
    XValue value = ErlangXValueFactory.create(new OtpErlangList(elements));
    ChildrenRecordingNode first = new ChildrenRecordingNode();
    value.computeChildren(first);
    ChildrenRecordingNode second = new ChildrenRecordingNode();
    value.computeChildren(second);
    assertEquals(150, first.myRemaining);
    first.myAddNextChildren.run();
    assertEquals(50, first.myRemaining);
    assertFalse(first.myLast);
    first.myAddNextChildren.run();
    assertTrue(first.myLast);
    assertEquals(250, first.myNames.size());
    assertEquals("[101]", first.myNames.get(100));
    assertEquals("[250]", first.myNames.get(249));
    assertEquals(100, second.myNames.size());
    second.myAddNextChildren.run();
    assertEquals("[101]", second.myNames.get(100));
  }

  public void testTupleChildrenAreComputedForASecondNode() {
    XValue value = ErlangXValueFactory.create(new OtpErlangTuple(new OtpErlangObject[]{
      new OtpErlangAtom("a"), new OtpErlangLong(2)}));
    value.computeChildren(new ChildrenRecordingNode());
    ChildrenRecordingNode second = new ChildrenRecordingNode();
    value.computeChildren(second);
    assertEquals(Arrays.asList("[1]", "[2]"), second.myNames);
    assertTrue(second.myLast);
  }

  private static class ChildrenRecordingNode implements XCompositeNode {
    private final List<String> myNames = new ArrayList<>();
    private boolean myLast;
    private int myRemaining;
    private Runnable myAddNextChildren;

    @Override
    public void addChildren(@NotNull XValueChildrenList children, boolean last) {
      for (int i = 0; i < children.size(); i++) {
        myNames.add(children.getName(i));
      }
      myLast = last;
    }

    @Override
    public void tooManyChildren(int remaining) {
    }

    @Override
    public void tooManyChildren(int remaining, @Nullable Runnable addNextChildren) {
      myRemaining = remaining;
      myAddNextChildren = addNextChildren;
    }

    @Override
    public void setAlreadySorted(boolean alreadySorted) {
    }

    @Override
    public void setErrorMessage(@NotNull String errorMessage) {
    }

    @Override
    public void setErrorMessage(@NotNull String errorMessage, @Nullable XDebuggerTreeNodeHyperlink link) {
    }

    @Override
    public void setMessage(@NotNull String message, @Nullable Icon icon, @NotNull SimpleTextAttributes attributes,
                           @Nullable XDebuggerTreeNodeHyperlink link) {
    }
  }

  private static void assertMarkedAsTooDeep(OtpErlangObject value) {
    RecordingNode node = new RecordingNode();
    ErlangXValueFactory.create(value).computePresentation(node, XValuePlace.TREE);
    assertEquals("<nested too deeply to show>", node.myValue);
    assertTrue("the value can still be expanded", node.myHasChildren);
  }

  private static class RecordingNode implements XValueNode {
    private String myValue;
    private boolean myHasChildren;

    @Override
    public void setPresentation(@Nullable Icon icon, @Nullable String type, @NotNull String value, boolean hasChildren) {
      myValue = value;
      myHasChildren = hasChildren;
    }

    @Override
    public void setPresentation(@Nullable Icon icon, @NotNull XValuePresentation presentation, boolean hasChildren) {
      fail("unexpected custom presentation");
    }

    @Override
    public void setFullValueEvaluator(@NotNull XFullValueEvaluator fullValueEvaluator) {
    }
  }
}
