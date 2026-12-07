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

package org.intellij.erlang.highlighting;

import org.intellij.erlang.inspection.ErlangConflictingBehavioursInspection;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

public class ErlangConflictingBehavioursInspectionTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  @Override
  protected void setUp() throws Exception {
    super.setUp();
    //noinspection unchecked
    myFixture.enableInspections(ErlangConflictingBehavioursInspection.class);
  }

  @Override
  protected String getTestDataPath() {
    return "testData/highlighting/behaviour/";
  }

  public void testOneCallbackRequiredByTwoBehaviours()   { doTest("conflictingTwo.erl", "b1.erl", "b3.erl"); }
  public void testTwoCallbacksRequiredByTwoBehaviours()  { doTest("conflictingTwoCallbacks.erl", "b1.erl", "b2.erl", "b3.erl"); }
  public void testOneCallbackRequiredByThreeBehaviours() { doTest("conflictingThreeOwners.erl", "b1.erl", "b3.erl", "b4.erl"); }
  public void testNoCommonCallbacks()                    { doTest("conflictingNone.erl", "b1.erl", "b2.erl"); }
  public void testDuplicateBehaviourListedOnce()         { doTest("conflictingDuplicate.erl", "b1.erl", "b3.erl"); }
  public void testUnresolvedBehaviourSkipped()           { doTest("conflictingUnresolved.erl", "b1.erl", "b3.erl"); }
  public void testFileWithoutModuleAttribute()           { doTest("conflictingNoModule.erl", "b1.erl", "b3.erl"); }
  public void testSharedOptionalCallbackNotExported()  { doTest("conflictingOptional.erl", "bOpt1.erl", "bOpt2.erl"); }
  public void testSharedOptionalCallbackExported()     { doTest("conflictingOptionalExported.erl", "bOpt1.erl", "bOpt2.erl"); }
  public void testOptionalInOneRequiredInOther()       { doTest("conflictingOptionalAndRequired.erl", "bOpt1.erl", "bReqExtra.erl"); }
  public void testOnlyRequiredCallbacksListed()        { doTest("conflictingRequiredAndOptional.erl", "bOpt1.erl", "bOpt3.erl"); }

  private void doTest(String... files) {
    myFixture.configureByFiles(files);
    myFixture.checkHighlighting(true, false, false);
  }
}
