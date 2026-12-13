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

package org.intellij.erlang.bif;

import junit.framework.TestCase;

public class ErlangBifDescriptorTest extends TestCase {
  public void testGetters() {
    ErlangBifDescriptor descriptor = new ErlangBifDescriptor("erlang", "element", 2, "N, Tuple", true);
    assertEquals("erlang", descriptor.getModule());
    assertEquals("element", descriptor.getName());
    assertEquals(2, descriptor.getArity());
    assertEquals("N, Tuple", descriptor.getParams());
    assertTrue(descriptor.isAutoImported());
    assertFalse(new ErlangBifDescriptor("erlang", "adler32", 1, "Data").isAutoImported());
  }

  public void testToStringWithModule() {
    assertEquals("erlang:abs/1", new ErlangBifDescriptor("erlang", "abs", 1, "Int", true).toString());
  }

  public void testToStringWithoutModule() {
    assertEquals("abs/1", new ErlangBifDescriptor("", "abs", 1, "Int").toString());
  }

  public void testEqualsSameInstance() {
    ErlangBifDescriptor descriptor = new ErlangBifDescriptor("erlang", "abs", 1, "Int");
    assertTrue(descriptor.equals(descriptor));
  }

  public void testEqualsNullAndOtherClass() {
    ErlangBifDescriptor descriptor = new ErlangBifDescriptor("erlang", "abs", 1, "Int");
    assertFalse(descriptor.equals(null));
    assertFalse(descriptor.equals("erlang:abs/1"));
  }

  public void testEqualsIgnoresParamsAndAutoImport() {
    ErlangBifDescriptor a = new ErlangBifDescriptor("erlang", "abs", 1, "Int", true);
    ErlangBifDescriptor b = new ErlangBifDescriptor("erlang", "abs", 1, "Number", false);
    assertEquals(a, b);
    assertEquals(a.hashCode(), b.hashCode());
    assertEquals(0, a.compareTo(b));
  }

  public void testNotEqualsDifferentArity() {
    assertFalse(new ErlangBifDescriptor("erlang", "element", 2, "N, Tuple")
                  .equals(new ErlangBifDescriptor("erlang", "element", 3, "N, Tuple, X")));
  }

  public void testNotEqualsDifferentModule() {
    assertFalse(new ErlangBifDescriptor("erlang", "abs", 1, "Int")
                  .equals(new ErlangBifDescriptor("math", "abs", 1, "Int")));
  }

  public void testNotEqualsDifferentName() {
    assertFalse(new ErlangBifDescriptor("erlang", "abs", 1, "Int")
                  .equals(new ErlangBifDescriptor("erlang", "hd", 1, "List")));
  }

  public void testHashCode() {
    int expected = 31 * (31 * "erlang".hashCode() + "abs".hashCode()) + 1;
    assertEquals(expected, new ErlangBifDescriptor("erlang", "abs", 1, "Int").hashCode());
  }

  public void testCompareToOrdersByModuleThenNameThenArity() {
    ErlangBifDescriptor erlangAbs = new ErlangBifDescriptor("erlang", "abs", 1, "Int");
    ErlangBifDescriptor mathPi = new ErlangBifDescriptor("math", "pi", 0, "");
    ErlangBifDescriptor erlangHd = new ErlangBifDescriptor("erlang", "hd", 1, "List");
    ErlangBifDescriptor erlangElement2 = new ErlangBifDescriptor("erlang", "element", 2, "N, Tuple");
    ErlangBifDescriptor erlangElement3 = new ErlangBifDescriptor("erlang", "element", 3, "N, Tuple, X");

    assertTrue(erlangAbs.compareTo(mathPi) < 0);
    assertTrue(mathPi.compareTo(erlangAbs) > 0);
    assertTrue(erlangAbs.compareTo(erlangHd) < 0);
    assertTrue(erlangHd.compareTo(erlangAbs) > 0);
    assertEquals(-1, erlangElement2.compareTo(erlangElement3));
    assertEquals(1, erlangElement3.compareTo(erlangElement2));
  }

  public void testCompareToModuleWinsOverName() {
    ErlangBifDescriptor erlangHd = new ErlangBifDescriptor("erlang", "hd", 1, "List");
    ErlangBifDescriptor mathAbs = new ErlangBifDescriptor("math", "abs", 1, "X");

    assertTrue(erlangHd.compareTo(mathAbs) < 0);
    assertTrue(mathAbs.compareTo(erlangHd) > 0);
  }

  public void testCompareToArityIsSignOfDifference() {
    ErlangBifDescriptor erlangSpawn1 = new ErlangBifDescriptor("erlang", "spawn", 1, "Fun");
    ErlangBifDescriptor erlangSpawn3 = new ErlangBifDescriptor("erlang", "spawn", 3, "Module, Function, Args");

    assertEquals(-1, erlangSpawn1.compareTo(erlangSpawn3));
    assertEquals(1, erlangSpawn3.compareTo(erlangSpawn1));
  }
}
