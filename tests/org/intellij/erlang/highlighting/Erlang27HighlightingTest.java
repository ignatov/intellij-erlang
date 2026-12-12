package org.intellij.erlang.highlighting;

import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import org.intellij.erlang.inspection.ErlangIllegalGuardInspection;
import org.intellij.erlang.inspection.ErlangIllegalPatternInspection;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;

public class Erlang27HighlightingTest extends ErlangHighlightingTestBase {
  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return new DefaultLightProjectDescriptor() {
      @Override
      public Sdk getSdk() {
        return ErlangSdkType.createMockSdk("testData/mockSdk-R27/", ErlangSdkRelease.V_27_0);
      }
    };
  }

  public void testErlang27SyntaxNoError() {
    enableErlang27SyntaxInspection();
    doTest();
  }

  public void testControlEscapeBadNameErrors() {
    doTest();
  }

  public void testTripleQuotedStringWhiteSpaceAfterOpening() {
    doTest();
  }

  public void testTripleQuotedStringVisibleCharAfterOpening() {
    doTest();
  }

  public void testIoFormatSigils() {
    myFixture.addFileToProject("io.erl", "-module(io).\n-export([format/2]).\nformat(_, _) -> ok.\n");
    myFixture.addFileToProject("io_lib.erl", "-module(io_lib).\n-export([format/2]).\nformat(_, _) -> [].\n");
    doTest();
  }

  public void testIoFormatMapOrderModifiers() {
    myFixture.addFileToProject("io.erl", "-module(io).\n-export([format/2]).\nformat(_, _) -> ok.\n");
    doTest();
  }

  public void testIoFormatMapOrderModifiersChecks() {
    myFixture.addFileToProject("io.erl", "-module(io).\n-export([format/2]).\nformat(_, _) -> ok.\n");
    doTest();
  }

  public void testIoFormatSigilWithHashDelimiter() {
    myFixture.addFileToProject("io.erl", "-module(io).\n-export([format/2]).\nformat(_, _) -> ok.\n");
    doTest();
  }

  public void testErlang27MoreThanThreeQuotes() {
    enableErlang27SyntaxInspection();
    doTest();
  }

  public void testWhitespaceAfterTripleQuotedStringOpening() {
    myFixture.configureByText("whitespace.erl",
                              "-module(whitespace).\n" +
                              "-export([three/0, four/0, five/0, seven/0, sigil/0]).\n" +
                              "three() -> \"\"\"   \n  text\n  \"\"\".\n" +
                              "four() -> \"\"\"\"   \n  text\n  \"\"\"\".\n" +
                              "five() -> \"\"\"\"\"   \n  text\n  \"\"\"\"\".\n" +
                              "seven() -> \"\"\"\"\"\"\"   \n  text\n  \"\"\"\"\"\"\".\n" +
                              "sigil() -> ~b\"\"\"\"   \n  text\n  \"\"\"\".\n");
    setUpInspections(myFixture);
    enableErlang27SyntaxInspection();
    myFixture.checkHighlighting(true, false, false);
  }

  public void testErlang29SyntaxError() {
    enableErlang29SyntaxInspection();
    doTest();
  }

  public void testRecordNameMacroParameter() {
    enableErlang29SyntaxInspection();
    doTest();
  }

  public void testErlang29RecordNameReservedWordOrVarError() {
    enableErlang29SyntaxInspection();
    doTest();
  }

  public void testErlang29SyntaxSingleValuedComprehensions() {
    enableErlang29SyntaxInspection();
    doTest();
  }

  public void testAutoImportByRelease27() {
    addErlangModuleWithFunctionsAutoImportedSince28();
    doTest();
  }

  // issue 1506: ceil/1, floor/1, min/2 and max/2 are guard BIFs
  public void testIllegalGuardCeilFloorMinMax() {
    myFixture.configureByFile("IllegalGuardCeilFloorMinMax.erl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalGuardLocalMaxAndArguments() {
    myFixture.configureByFile("IllegalGuardLocalMaxAndArguments.erl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalGuardImportedMin() {
    myFixture.configureByFile("IllegalGuardImportedMin.erl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalGuardImportedFromErlang() {
    myFixture.configureByFile("IllegalGuardImportedFromErlang.erl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalGuardImportedFromErlangNoAutoImport() {
    myFixture.configureByFile("IllegalGuardImportedFromErlangNoAutoImport.erl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  // issue 1805: no_auto_import without an import leaves abs/1 undefined, so erlc says "illegal guard expression"
  public void testIllegalGuardNoAutoImportWithoutImport() {
    myFixture.configureByFile("IllegalGuardNoAutoImportWithoutImport.erl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalGuardNoAutoImportAllWithoutImport() {
    myFixture.configureByFile("IllegalGuardNoAutoImportAllWithoutImport.erl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalGuardNoAutoImportIsRecord() {
    myFixture.configureByFile("IllegalGuardNoAutoImportIsRecord.erl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalGuardNoAutoImportHeaderImport() {
    myFixture.configureByFiles("IllegalGuardNoAutoImportHeaderImport.erl", "IllegalGuardNoAutoImportHeaderImport.hrl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class, ErlangIllegalPatternInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalGuardNoAutoImportInBranch() {
    myFixture.configureByFile("IllegalGuardNoAutoImportInBranch.erl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalGuardFunExpression() {
    myFixture.configureByFile("IllegalGuardFunExpression.erl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalGuardImportedOtherArity() {
    myFixture.configureByFile("IllegalGuardImportedOtherArity.erl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalGuardNoAutoImportTupleSignature() {
    myFixture.configureByFile("IllegalGuardNoAutoImportTupleSignature.erl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalGuardNoAutoImportOtherOptions() {
    myFixture.configureByFile("IllegalGuardNoAutoImportOtherOptions.erl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalGuardNoAutoImportInIfBranch() {
    myFixture.configureByFile("IllegalGuardNoAutoImportInIfBranch.erl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalGuardNoAutoImportHeaderOtherImport() {
    myFixture.configureByFiles("IllegalGuardNoAutoImportHeaderOtherImport.erl", "IllegalGuardNoAutoImportHeaderOtherImport.hrl");
    myFixture.enableInspections(ErlangIllegalGuardInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  // issue 1771: ceil/1, floor/1, min/2 and max/2 are guard BIFs in a binary segment size and a map key pattern
  public void testIllegalPatternSizeGuardBifs() {
    myFixture.configureByFile("IllegalPatternSizeGuardBifs.erl");
    myFixture.enableInspections(ErlangIllegalPatternInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalPatternSizeGuardBifsQualifiedLocalImported() {
    myFixture.configureByFile("IllegalPatternSizeGuardBifsQualifiedLocalImported.erl");
    myFixture.enableInspections(ErlangIllegalPatternInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  // issue 1805: no_auto_import without an import leaves max/2 undefined in a binary segment size and a map key pattern
  public void testIllegalPatternSizeGuardBifsNoAutoImport() {
    myFixture.configureByFile("IllegalPatternSizeGuardBifsNoAutoImport.erl");
    myFixture.enableInspections(ErlangIllegalPatternInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }

  public void testIllegalPatternNoAutoImportIsRecord() {
    myFixture.configureByFile("IllegalPatternNoAutoImportIsRecord.erl");
    myFixture.enableInspections(ErlangIllegalPatternInspection.class);
    myFixture.checkHighlighting(true, false, false);
  }
}
