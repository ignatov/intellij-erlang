/*
 * Copyright 2012-2014 Sergey Ignatov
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

package org.intellij.erlang.documentation;

import com.intellij.codeInsight.lookup.LookupElement;
import com.intellij.codeInsight.navigation.CtrlMouseHandler;
import com.intellij.navigation.ItemPresentation;
import com.intellij.navigation.NavigationItem;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.application.WriteAction;
import com.intellij.openapi.projectRoots.ProjectJdkTable;
import com.intellij.openapi.projectRoots.Sdk;
import com.intellij.openapi.projectRoots.SdkModificator;
import com.intellij.openapi.roots.JavadocOrderRootType;
import com.intellij.openapi.roots.LibraryOrderEntry;
import com.intellij.openapi.roots.ModuleRootManager;
import com.intellij.openapi.roots.ModuleRootModificationUtil;
import com.intellij.openapi.roots.OrderEntry;
import com.intellij.openapi.roots.OrderRootType;
import com.intellij.openapi.roots.ProjectRootManager;
import com.intellij.openapi.roots.libraries.Library;
import com.intellij.openapi.util.Computable;
import com.intellij.openapi.vfs.LocalFileSystem;
import com.intellij.openapi.vfs.VirtualFile;
import com.intellij.psi.ElementDescriptionUtil;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiReference;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.testFramework.LightProjectDescriptor;
import com.intellij.testFramework.fixtures.DefaultLightProjectDescriptor;
import com.intellij.usageView.UsageViewTypeLocation;
import com.sun.net.httpserver.HttpServer;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.ErlangMacrosDefinition;
import org.intellij.erlang.psi.ErlangModule;
import org.intellij.erlang.psi.ErlangTypeDefinition;
import org.intellij.erlang.psi.impl.ErlangMacroResolve;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.io.BufferedReader;
import java.io.IOException;
import java.io.OutputStream;
import java.io.StringReader;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

@SuppressWarnings("ConstantConditions")
public class ErlangDocumentationProviderTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private ErlangDocumentationProvider myErlangDocProvider;

  @Override
  public void setUp() throws Exception {
    super.setUp();
    myErlangDocProvider = new ErlangDocumentationProvider();
    setUpProjectSdk();
  }

  public void testExternalUrlSdkFunction() {
    doTestGetUrls("https://www.erlang.org/doc/apps/stdlib/lists.html#foreach/2",
                  """
                    -module(test).
                    test() ->
                        lists:for<caret>each(foo, bar).
                    """);
  }

  // #2107: the Erlang SDK is the SDK of the module only, the project has none
  public void testSdkFunctionHasExternalDocWithModuleSdkOnly() {
    runWithModuleSdk(null, () -> {
      PsiElement element = resolveElementAtCaret("""
                                                   -module(test).
                                                   test() ->
                                                       lists:for<caret>each(foo, bar).
                                                   """);
      assertInstanceOf(element, ErlangFunction.class);
      assertEquals("lists.erl", element.getContainingFile().getName());
      assertTrue("an OTP function must have the OTP documentation when the Erlang SDK is the module SDK",
                 myErlangDocProvider.hasDocumentationFor(element, null));
      assertEquals(List.of("https://www.erlang.org/doc/apps/stdlib/lists.html#foreach/2"),
                   myErlangDocProvider.getUrlFor(element, null));
    });
  }

  // #2107: the popup shows this local documentation when the OTP page cannot be fetched
  public void testGenerateDocSdkFunctionFromSourceWithModuleSdkOnly() {
    runWithModuleSdk(null, () -> {
      PsiElement element = resolveElementAtCaret("""
                                                   -module(test).
                                                   test() ->
                                                       lists:for<caret>each(foo, bar).
                                                   """);
      assertInstanceOf(element, ErlangFunction.class);
      assertTrue(myErlangDocProvider.hasDocumentationFor(element, null));
      String doc = myErlangDocProvider.generateDoc(element, null);
      assertNotNull(doc);
      assertTrue(doc, doc.startsWith("<pre><b>Specification:</b><br/> foreach(Fun, List) -&gt; ok when"));
    });
  }

  // #2107: without a specification and a comment there is no local documentation, so the popup says so
  public void testGenerateDocSdkFunctionWithoutSpecAndComment() {
    PsiElement element = resolveElementAtCaret("""
                                                 -module(test).
                                                 test() ->
                                                     lists:for<caret>each(foo, bar).
                                                 """);
    assertInstanceOf(element, ErlangFunction.class);
    String doc = myErlangDocProvider.generateDoc(element, null);
    assertNotNull(doc);
    assertTrue(doc, doc.startsWith("<pre><b>Specification:</b><br/> foreach(Fun, List) -&gt; ok when"));
    ErlangFunction seqLoop = ((ErlangFile)element.getContainingFile()).getFunction("seq_loop", 3);
    assertNotNull(seqLoop);
    assertNull(myErlangDocProvider.generateDoc(seqLoop, null));
  }

  // #2107: the popup shows the module comment when the OTP page cannot be fetched
  public void testGenerateDocSdkModuleFromSource() {
    PsiElement element = resolveElementAtCaret("""
                                                 -module(test).
                                                 test() ->
                                                     probe_d<caret>oc:bar().
                                                 """);
    assertInstanceOf(element, ErlangModule.class);
    assertTrue(myErlangDocProvider.hasDocumentationFor(element, null));
    assertEquals("<pre> Probes the documentation of a module.</pre>", myErlangDocProvider.generateDoc(element, null));
  }

  public void testExternalUrlSdkModuleWithModuleSdkOnly() {
    runWithModuleSdk(null, () -> doTestGetUrls("https://www.erlang.org/doc/apps/stdlib/lists.html",
                                               """
                                                 -module(test).
                                                 test() ->
                                                     lis<caret>ts:foreach(foo, bar).
                                                 """));
  }

  public void testExternalUrlSdkTypeWithModuleSdkOnly() {
    runWithModuleSdk(null, () -> doTestGetUrls("https://www.erlang.org/doc/apps/kernel/file.html#t:file_info/0",
                                               """
                                                 -module(test).
                                                 -spec test(file:fil<caret>e_info()) -> ok.
                                                 test(_FileInfo) -> ok.
                                                 """));
  }

  // #2107: the project SDK is another Erlang SDK, of a release with another documentation URL
  public void testExternalUrlSdkFunctionUsesReleaseOfModuleSdk() {
    Sdk otherSdk = ErlangSdkType.createMockSdk("testData/mockSdk-R27/", ErlangSdkRelease.V_27_0);
    WriteAction.run(() -> ProjectJdkTable.getInstance().addJdk(otherSdk));
    runWithModuleSdk(otherSdk, () -> doTestGetUrls("https://www.erlang.org/doc/apps/stdlib/lists.html#foreach/2",
                                                   """
                                                     -module(test).
                                                     test() ->
                                                         lists:for<caret>each(foo, bar).
                                                     """));
  }

  /**
   * Runs the test with the Erlang SDK of the class as the SDK of the module and the given project SDK.
   */
  private void runWithModuleSdk(@Nullable Sdk projectSdk, @NotNull Runnable test) {
    ProjectRootManager projectRootManager = ProjectRootManager.getInstance(getProject());
    Sdk erlangSdk = projectRootManager.getProjectSdk();
    assertNotNull(erlangSdk);
    Sdk originalModuleSdk = ModuleRootManager.getInstance(getModule()).getSdk();
    boolean moduleSdkInherited = ModuleRootManager.getInstance(getModule()).isSdkInherited();
    ModuleRootModificationUtil.setModuleSdk(getModule(), erlangSdk);
    WriteAction.run(() -> projectRootManager.setProjectSdk(projectSdk));
    try {
      assertSame(erlangSdk, ModuleRootManager.getInstance(getModule()).getSdk());
      test.run();
    }
    finally {
      WriteAction.run(() -> projectRootManager.setProjectSdk(erlangSdk));
      if (moduleSdkInherited) {
        ModuleRootModificationUtil.setSdkInherited(getModule());
      }
      else {
        ModuleRootModificationUtil.setModuleSdk(getModule(), originalModuleSdk);
      }
    }
  }

  public void testExternalUrlSdkBif() {
    doTestGetUrls("https://www.erlang.org/doc/apps/stdlib/lists.html#member/2",
                  """
                    -module(test).
                    test() ->
                        lists:mem<caret>ber(foo, bar).
                    """);
  }

  public void testExternalUrlSdkModule() {
    doTestGetUrls("https://www.erlang.org/doc/apps/stdlib/lists.html",
                  """
                    -module(test).
                    test() ->
                        lis<caret>ts:foreach(foo, bar).
                  """);
  }

  public void testExternalUrlSdkType() {
    doTestGetUrls("https://www.erlang.org/doc/apps/kernel/file.html#t:file_info/0",
                  """
                    -module(test).
                    -spec test(file:fil<caret>e_info()) -> ok.
                    test(_FileInfo) -> ok.
                    """);
  }

  public void testExternalUrlSdkBifFromErts() {
    doTestGetUrls("https://www.erlang.org/doc/apps/erts/erlang.html#length/1",
                  """
                    -module(test).
                    test() ->
                        erlang:len<caret>gth([]).
                    """);
  }

  public void testExternalUrlErtsModule() {
    doTestGetUrls("https://www.erlang.org/doc/apps/erts/erlang.html",
                  """
                    -module(test).
                    test() ->
                        erl<caret>ang:length([]).
                  """);
  }

  public void testExternalUrlSdkFunctionInNestedSourceDir() {
    doTestGetUrls("https://www.erlang.org/doc/apps/inets/httpc.html#request/1",
                  """
                    -module(test).
                    test() ->
                        httpc:req<caret>uest(u).
                    """);
  }

  public void testExternalUrlSdkModuleInNestedSourceDir() {
    doTestGetUrls("https://www.erlang.org/doc/apps/inets/httpc.html",
                  """
                    -module(test).
                    test() ->
                        htt<caret>pc:request(u).
                    """);
  }

  public void testExternalUrlSdkTypeInNestedSourceDir() {
    doTestGetUrls("https://www.erlang.org/doc/apps/inets/httpc.html#t:request_id/0",
                  """
                    -module(test).
                    -spec test(httpc:request<caret>_id()) -> ok.
                    test(_RequestId) -> ok.
                    """);
  }

  // #1955: the anchor of a type with parameters names its arity, not /0
  public void testExternalUrlSdkTypeWithParameters() {
    doTestGetUrls("https://www.erlang.org/doc/apps/stdlib/queue.html#t:queue/1",
                  """
                    -module(test).
                    -spec test(queue:que<caret>ue(integer())) -> ok.
                    test(_Queue) -> ok.
                    """);
  }

  public void testExternalUrlSdkTypeWithoutParametersNextToOneWithParameters() {
    doTestGetUrls("https://www.erlang.org/doc/apps/stdlib/queue.html#t:queue/0",
                  """
                    -module(test).
                    -spec test(queue:que<caret>ue()) -> ok.
                    test(_Queue) -> ok.
                    """);
  }

  // #1993: OTP publishes no page for modules below <app>/examples/<dir>, such as wx/examples/demo/ex_button.erl
  public void testNoExternalUrlSdkExampleModuleInSubdirectory() {
    doTestNoUrls("""
                   -module(test).
                   test() ->
                       ex_button:sta<caret>rt(c).
                   """);
  }

  // #1993: an example module with a -moduledoc, such as stdlib/examples/erl_id_trans.erl, has a page
  public void testExternalUrlSdkExampleModuleWithModuleDoc() {
    doTestGetUrls("https://www.erlang.org/doc/apps/stdlib/erl_id_trans.html#parse_transform/2",
                  """
                    -module(test).
                    test() ->
                        erl_id_trans:parse_<caret>transform([], []).
                    """);
  }

  public void testNoExternalUrlSdkExampleModuleWithModuleDocFalse() {
    doTestNoUrls("""
                   -module(test).
                   test() ->
                       erl_hidden_example:r<caret>un().
                   """);
  }

  // #1993: an application that keeps its sources outside src, as hipe kept hipe.erl in main
  public void testExternalUrlSdkFunctionInNonSrcDir() {
    doTestGetUrls("https://www.erlang.org/doc/apps/hipe/hipe.html#c/1",
                  """
                    -module(test).
                    test() ->
                        hipe:<caret>c(m).
                    """);
  }

  // #1993: an SDK source root above the lib folder, as an attached Erlang home
  public void testExternalUrlSdkFunctionUnderRootAboveLib() {
    doTestGetUrls("https://www.erlang.org/doc/apps/kernel/probe_mod.html#foo/0",
                  """
                    -module(test).
                    test() ->
                        probe_mod:f<caret>oo().
                    """);
  }

  public void testNoExternalUrlSdkExampleModuleInSubdirectoryUnderRootAboveLib() {
    doTestNoUrls("""
                   -module(test).
                   test() ->
                       ex_home_demo:st<caret>art().
                   """);
  }

  public void testNoExternalUrlSdkExampleModule() {
    doTestNoUrls("""
                   -module(test).
                   test() ->
                       et_demo:sim_<caret>trans().
                   """);
  }

  public void testGenerateDocSdkExampleModuleFromSource() {
    doTestGenerateDoc("<pre><b>Specification:</b><br/> sim_trans() -&gt; ok<br/><br/><b>Comment:</b><br/> Simulates a transaction.</pre>",
                      """
                        -module(test).
                        test() ->
                            et_demo:sim_<caret>trans().
                        """);
  }

  private void doTestNoUrls(@NotNull String text) {
    PsiElement element = resolveElementAtCaret(text);
    List<String> urls = myErlangDocProvider.getUrlFor(element, null);
    assertTrue("Expected no documentation URLs, got " + urls, urls == null || urls.isEmpty());
  }

  public void testGenerateDocSdkFunctionInNestedSourceDir() {
    doTestExternalDoc(
      "<html>\n" +
      ErlangSdkDocProviderBase.HTTP_STYLE +
      "<body>\n" +
      "    <p><a name=\"request-1\"></a><span class=\"bold_code\">request(Url) -&gt; Result</span><br>" +
      "<div class=\"REFBODY\"><p>Sends a request to <span class=\"code\">Url</span>.</p></div></p>\n" +
      "</body></html>\n",
      """
        -module(test).
        test() ->
            httpc:req<caret>uest(u).
        """);
  }

  public void testGenerateModernDocSdkFunction() throws Exception {
    String doc = retrieveDoc("""
                               -module(test).
                               test() ->
                                   io:for<caret>mat("hello").
                               """,
                             modernFunctionSection("fread/2", "fread(Prompt, Format)", "", "<p>Documentation for fread/2.</p>") +
                             modernFunctionSection("format/1", "format(Format)", "",
                                                   "<p>Equivalent to <a href=\"#format/2\"><code class=\"inline\">format(Format, [])</code></a>.</p>") +
                             modernFunctionSection("format/2", "format(Format, Data)", "", "<p>Documentation for format/2.</p>"));
    assertEquals("<h1 class=\"signature\" translate=\"no\">format(Format)</h1>\n" +
                 "<div class=\"specs\">\n" +
                 "\n" +
                 "          <pre translate=\"no\">-spec format() -&gt; term().</pre>\n" +
                 "\n" +
                 "      </div>\n" +
                 "\n" +
                 "<p>Equivalent to <a href=\"psi_element://io#format/2\"><code class=\"inline\">format(Format, [])</code></a>.</p>\n",
                 doc);
  }

  public void testGenerateModernDocSdkLastFunction() throws Exception {
    String doc = retrieveDoc("""
                               -module(test).
                               test() ->
                                   io:for<caret>mat("hello").
                               """,
                             modernFunctionSection("fread/2", "fread(Prompt, Format)", "", "<p>Documentation for fread/2.</p>") +
                             modernFunctionSection("format/1", "format(Format)", "", "<p>Equivalent to format(Format, []).</p>") +
                             """

                                   </div>
                                 </section>

                                   <footer class="footer">
                                     <p>Built using ExDoc</p>
                                   </footer>
                               <script src="dist/app.js"></script>
                               """);
    assertEquals("<h1 class=\"signature\" translate=\"no\">format(Format)</h1>\n" +
                 "<div class=\"specs\">\n" +
                 "\n" +
                 "          <pre translate=\"no\">-spec format() -&gt; term().</pre>\n" +
                 "\n" +
                 "      </div>\n" +
                 "\n" +
                 "<p>Equivalent to format(Format, []).</p>\n",
                 doc);
  }

  public void testGenerateModernDocSdkDeprecatedFunction() throws Exception {
    String doc = retrieveDoc("""
                               -module(test).
                               test() ->
                                   io:for<caret>mat("hello").
                               """,
                             modernFunctionSection("format/1", "format(Format)",
                                                   """
                                                       <span class="note">(auto-imported)</span>
                                                   """,
                                                   "<p>Returns the tuple <code class=\"inline\">{MegaSecs, Secs, MicroSecs}</code>.</p>")
                               .replace("  <section class=\"docstring\">", """
                                   <div class="deprecated">
                                     This function is deprecated.
                                   </div>

                                 <section class="docstring">"""));
    assertEquals("""
                   <h1 class="signature" translate="no">format(Format)</h1>
                   <span class="note">(auto-imported)</span>
                   <div class="deprecated">
                       This function is deprecated.
                     </div>
                   <div class="specs">

                             <pre translate="no">-spec format() -&gt; term().</pre>

                         </div>

                   <p>Returns the tuple <code class="inline">{MegaSecs, Secs, MicroSecs}</code>.</p>
                   """, doc);
  }

  public void testGenerateModernDocSdkModule() throws Exception {
    String doc = retrieveDoc("""
                               -module(test).
                               test() ->
                                   lis<caret>ts:foreach(foo, bar).
                               """,
                             """
                               <div id="top-content">
                                 <div class="heading-with-actions top-heading">
                                   <h1><span translate="no">lists</span></h1>
                                 </div>

                                   <section id="moduledoc">
                               <p>List processing functions.</p><section role="note" class="admonition"><p>See <a href="../../apps/kernel/file.html#open/2"><code class="inline">file:open/2</code></a>.</p></section>
                                    </section>
                                   </section>

                               </div>

                                 <section id="summary" class="details-list">
                               """);
    assertEquals("""
                   <p>List processing functions.</p><section role="note" class="admonition"><p>See <a href="psi_element://file#open/2"><code class="inline">file:open/2</code></a>.</p></section>
                        </section>
                   """, doc);
  }

  public void testGenerateModernDocSdkType() throws Exception {
    String doc = retrieveDoc("""
                               -module(test).
                               -spec test(file:fil<caret>e_info()) -> ok.test(_FileInfo) ->
                                   ok.
                               """,
                             modernFunctionSection("t:fd/0", "fd()", "", "<p>A file descriptor.</p>") +
                             modernFunctionSection("t:file_info/0", "file_info()", "", "<p>File information.</p>") +
                             modernFunctionSection("file_info/1", "file_info(Name)", "", "<p>A function.</p>"));
    assertEquals("<h1 class=\"signature\" translate=\"no\">file_info()</h1>\n" +
                 "<p>File information.</p>\n",
                 doc);
  }

  // #1954: queue:queue/0 and queue:queue/1 are both on the page, the popup must show the arity asked for
  public void testGenerateModernDocSdkTypeWithTwoArities() throws Exception {
    String doc = retrieveDoc("""
                               -module(test).
                               -spec test(queue:que<caret>ue(integer())) -> ok.
                               test(_Queue) -> ok.
                               """,
                             modernFunctionSection("t:queue/0", "queue()", "", "<p>Equivalent to queue(_).</p>") +
                             modernFunctionSection("t:queue/1", "queue(Item)", "", "<p>A queue of Item.</p>") +
                             modernFunctionSection("new/0", "new()", "", "<p>A function.</p>"));
    assertEquals("<h1 class=\"signature\" translate=\"no\">queue(Item)</h1>\n" +
                 "<p>A queue of Item.</p>\n",
                 doc);
  }

  public void testGenerateModernDocSdkTypeWithTwoAritiesZeroArity() throws Exception {
    String doc = retrieveDoc("""
                               -module(test).
                               -spec test(queue:que<caret>ue()) -> ok.
                               test(_Queue) -> ok.
                               """,
                             modernFunctionSection("t:queue/1", "queue(Item)", "", "<p>A queue of Item.</p>") +
                             modernFunctionSection("t:queue/0", "queue()", "", "<p>Equivalent to queue(_).</p>") +
                             modernFunctionSection("new/0", "new()", "", "<p>A function.</p>"));
    assertEquals("<h1 class=\"signature\" translate=\"no\">queue()</h1>\n" +
                 "<p>Equivalent to queue(_).</p>\n",
                 doc);
  }

  public void testGenerateDocSdkBif() {
    doTestExternalDoc(
      "<html>\n" +
        ErlangSdkDocProviderBase.HTTP_STYLE +
        "<body>\n" +
        "    <p><a name=\"member-2\"><span class=\"bold_code\">member(Elem, List) -&gt; boolean()</span></a><br></p><div class=\"REFBODY\">\n" +
        "<p>Types:</p>\n" +
        "        <div class=\"REFTYPES\">\n" +
        "<span class=\"bold_code\">Elem = term()</span><br>\n" +
        "</div>\n" +
        "        <div class=\"REFTYPES\">\n" +
        "<span class=\"bold_code\">List = [term()]</span><br>\n" +
        "</div>\n" +
        "      </div>\n" +
        "<div class=\"REFBODY\"><p>\n" +
        "        <p>Returns <span class=\"code\">true</span> if <span class=\"code\">Elem</span> matches some element of\n" +
        "          <span class=\"code\">List</span>, otherwise <span class=\"code\">false</span>.</p>\n" +
        "      </p></div>\n" +
        "</body></html>\n",
      """
        -module(test).
        test() ->
            lists:mem<caret>ber(foo, bar).
        """);
  }

  public void testGenerateDocSdkFunction() {
    doTestExternalDoc(
      "<html>\n" +
        ErlangSdkDocProviderBase.HTTP_STYLE +
        "<body>\n" +
        "    <p><a name=\"foreach-2\"></a><span class=\"bold_code\">foreach(Fun, List) -&gt; ok</span><br><div class=\"REFBODY\"><p>Types:</p>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Fun = fun((Elem :: T) -&gt; term())</span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">List = [T]</span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">T = term()</span></div>\n" +
        "</div></p>\n" +
        "<div class=\"REFBODY\"><p>\n" +
        "        <p>Calls <span class=\"code\">Fun(Elem)</span> for each element <span class=\"code\">Elem</span> in\n" +
        "          <span class=\"code\">List</span>. This function is used for its side effects and\n" +
        "          the evaluation order is defined to be the same as the order\n" +
        "          of the elements in the list.</p>\n" +
        "      </p></div>\n" +
        "</body></html>\n",
      """
        -module(test).
        test() ->
            lists:for<caret>each(foo, bar).
        """);
  }

  public void testGenerateDocSdkFunctionMulti() {
    doTestExternalDoc(
      "<html>\n" +
        ErlangSdkDocProviderBase.HTTP_STYLE +
        "<body>\n" +
        "    <p><a name=\"seq-2\"></a><span class=\"bold_code\">seq(From, To) -&gt; Seq</span><br><a name=\"seq-3\"></a><span class=\"bold_code\">seq(From, To, Incr) -&gt; Seq</span><br><div class=\"REFBODY\"><p>Types:</p>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">From = To = Incr = integer()</span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\"></span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\"></span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Seq = [integer()]</span></div>\n" +
        "</div></p>\n" +
        "<div class=\"REFBODY\"><p>\n" +
        "        <p>Returns a sequence of integers which starts with <span class=\"code\">From</span>\n" +
        "          and contains the successive results of adding <span class=\"code\">Incr</span> to\n" +
        "          the previous element, until <span class=\"code\">To</span> has been reached or\n" +
        "          passed (in the latter case, <span class=\"code\">To</span> is not an element of\n" +
        "          the sequence). <span class=\"code\">Incr</span> defaults to 1.</p>\n" +
        "        <p>Failure: If <span class=\"code\">To&lt;From-Incr</span> and <span class=\"code\">Incr</span>\n" +
        "          is positive, or if <span class=\"code\">To&gt;From-Incr</span> and <span class=\"code\">Incr</span> is\n" +
        "          negative, or if <span class=\"code\">Incr==0</span> and <span class=\"code\">From/=To</span>.</p>\n" +
        "        <p>The following equalities hold for all sequences:</p>\n" +
        "        <div class=\"example\"><pre>\n" +
        "length(lists:seq(From, To)) == To-From+1\n" +
        "length(lists:seq(From, To, Incr)) == (To-From+Incr) div Incr</pre></div>\n" +
        "        <p>Examples:</p>\n" +
        "        <div class=\"example\"><pre>\n" +
        "&gt; <span class=\"bold_code\">lists:seq(1, 10).</span>\n" +
        "[1,2,3,4,5,6,7,8,9,10]\n" +
        "&gt; <span class=\"bold_code\">lists:seq(1, 20, 3).</span>\n" +
        "[1,4,7,10,13,16,19]\n" +
        "&gt; <span class=\"bold_code\">lists:seq(1, 0, 1).</span>\n" +
        "[]\n" +
        "&gt; <span class=\"bold_code\">lists:seq(10, 6, 4).</span>\n" +
        "[]\n" +
        "&gt; <span class=\"bold_code\">lists:seq(1, 1, 0).</span>\n" +
        "[1]</pre></div>\n" +
        "      </p></div>\n" +
        "</body></html>\n",
      """
        -module(test).
        test() ->
            lists:s<caret>eq(foo, bar, blah).
        """);
  }

  public void testGenerateDocSdkLastFunction() {
    doTestExternalDoc(
      "<html>\n" +
        ErlangSdkDocProviderBase.HTTP_STYLE +
        "<body>\n" +
        "    <p><a name=\"zipwith3-4\"></a><span class=\"bold_code\">zipwith3(Combine, List1, List2, List3) -&gt; List4</span><br><div class=\"REFBODY\"><p>Types:</p>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Combine = fun((X, Y, Z) -&gt; T)</span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">List1 = [X]</span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">List2 = [Y]</span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">List3 = [Z]</span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">List4 = [T]</span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">X = Y = Z = T = term()</span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\"></span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\"></span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\"></span></div>\n" +
        "</div></p>\n" +
        "<div class=\"REFBODY\"><p>\n" +
        "        <p>Combine the elements of three lists of equal length into one\n" +
        "          list. For each triple <span class=\"code\">X, Y, Z</span> of list elements from\n" +
        "          the three lists, the element in the result list will be\n" +
        "          <span class=\"code\">Combine(X, Y, Z)</span>.</p>\n" +
        "        <p><span class=\"code\">zipwith3(fun(X, Y, Z) -&gt; {X,Y,Z} end, List1, List2, List3)</span> is equivalent to <span class=\"code\">zip3(List1, List2, List3)</span>.</p>\n" +
        "        <p>Examples:</p>\n" +
        "        <div class=\"example\"><pre>\n" +
        "&gt; <span class=\"bold_code\">lists:zipwith3(fun(X, Y, Z) -&gt; X+Y+Z end, [1,2,3], [4,5,6], [7,8,9]).</span>\n" +
        "[12,15,18]\n" +
        "&gt; <span class=\"bold_code\">lists:zipwith3(fun(X, Y, Z) -&gt; [X,Y,Z] end, [a,b,c], [x,y,z], [1,2,3]).</span>\n" +
        "[[a,x,1],[b,y,2],[c,z,3]]</pre></div>\n" +
        "      </p></div>\n" +
        "  \n" +
        "</div>\n" +
        "</body></html>\n",
      """
        -module(test).
        test() ->
            lists:zip<caret>with3(foo, bar, preved, medved).
        """);
  }

  public void testGenerateDocSdkModule() {
    doTestExternalDoc(
      "<html>\n" +
        ErlangSdkDocProviderBase.HTTP_STYLE +
        "<body>\n" +
        "  <h3>MODULE</h3><div class=\"REFBODY\">lists</div>\n" +
        "  <h3>MODULE SUMMARY</h3>\n" +
        "<div class=\"REFBODY\">List Processing Functions</div>\n" +
        "  <h3>DESCRIPTION</h3>\n" +
        "<div class=\"REFBODY\"><p>\n" +
        "    <p>This module contains functions for list processing.</p>\n" +
        "\n" +
        "    <p>Unless otherwise stated, all functions assume that position\n" +
        "      numbering starts at 1. That is, the first element of a list is at\n" +
        "      position 1.</p>\n" +
        "\n" +
        "    <p>Two terms <span class=\"code\">T1</span> and <span class=\"code\">T2</span> compare equal if\n" +
        "      <span class=\"code\">T1 == T2</span> evaluates to <span class=\"code\">true</span>. They match\n" +
        "      if <span class=\"code\">T1 =:= T2</span> evaluates to <span class=\"code\">true</span>.</p>\n" +
        "\n" +
        "    <p>Whenever an <a name=\"ordering_function\"></a><strong>ordering function</strong>\n" +
        "      <span class=\"code\">F</span> is expected as argument, it is assumed that the\n" +
        "      following properties hold of <span class=\"code\">F</span> for all x, y and z:</p>\n" +
        "    <ul>\n" +
        "      <li>\n" +
        "<p>if x <span class=\"code\">F</span> y and y <span class=\"code\">F</span> x then x = y (<span class=\"code\">F</span>\n" +
        "        is antisymmetric);</p>\n" +
        "      </li>\n" +
        "      <li>\n" +
        "<p>if x <span class=\"code\">F</span> y and y <span class=\"code\">F</span> z then x <span class=\"code\">F</span> z\n" +
        "        (<span class=\"code\">F</span> is transitive);</p>\n" +
        "      </li>\n" +
        "      <li>\n" +
        "<p>x <span class=\"code\">F</span> y or y <span class=\"code\">F</span> x (<span class=\"code\">F</span> is total).</p>\n" +
        "      </li>\n" +
        "    </ul>\n" +
        "    <p>An example of a typical ordering function is less than or equal\n" +
        "      to, <span class=\"code\">=&lt;/2</span>.</p>\n" +
        "\n" +
        "  </p></div>\n" +
        "</body></html>\n",
      """
        -module(test).
        test() ->
            lis<caret>ts:foreach(foo, bar).
        """);
  }

  public void testGenerateDocSdkType() {
    doTestExternalDoc(
      "<html>\n" +
        ErlangSdkDocProviderBase.HTTP_STYLE +
        "<body>\n" +
        "      <span class=\"bold_code\"><a name=\"type-file_info\">file_info()</a> = <br>    #file_info{size = undefined | integer() &gt;= 0,<br>               type = undefined<br>                     | device<br>                     | directory<br>                     | other<br>                     | regular<br>                     | symlink,<br>               access = undefined<br>                       | read<br>                       | write<br>                       | read_write<br>                       | none,<br>               atime = undefined | <span class=\"bold_code\"><a href=\"psi_element://file#type-date_time\">file:date_time()</a></span> | integer(),<br>               mtime = undefined | <span class=\"bold_code\"><a href=\"psi_element://file#type-date_time\">file:date_time()</a></span> | integer(),<br>               ctime = undefined | <span class=\"bold_code\"><a href=\"psi_element://file#type-date_time\">file:date_time()</a></span> | integer(),<br>               mode = undefined | integer(),<br>               links = undefined | integer() &gt;= 0,<br>               major_device = undefined | integer(),<br>               minor_device = undefined | integer(),<br>               inode = undefined | integer(),<br>               uid = undefined | integer(),<br>               gid = undefined | integer()}</span><br></p>    <p>\n" +
        "</body></html>\n",
      """
        -module(test).
        -spec test(file:fil<caret>e_info()) -> ok.test(_FileInfo) ->
            ok.
        """);
  }

  public void testGenerateDocSdkLastType() {
    doTestExternalDoc(
      "<html>\n" +
        ErlangSdkDocProviderBase.HTTP_STYLE +
        "<body>\n" +
        "      <span class=\"bold_code\"><a name=\"type-sendfile_option\">sendfile_option()</a> = {chunk_size, integer() &gt;= 0}</span><br></p>   \n" +
        "\n" +
        "</body></html>\n",
      """
        -module(test).
        -spec test(file:send<caret>file_option()) -> ok.test(_SendFileOption) ->
            ok.
        """);
  }

  public void testLinkConverterLocal() {
    // <a href="#write_$FUNC$-$ARITY$">
    // <a href="#type-$TYPE$">
    doTestExternalDoc(
      "<html>\n" +
        ErlangSdkDocProviderBase.HTTP_STYLE +
        "<body>\n" +
        "    <p><a name=\"change_time-2\"></a><span class=\"bold_code\">change_time(Filename, Mtime) -&gt; ok | {error, Reason}</span><br><div class=\"REFBODY\"><p>Types:</p>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Filename = <span class=\"bold_code\"><a href=\"psi_element://file#type-name\">name()</a></span></span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Mtime = <span class=\"bold_code\"><a href=\"psi_element://file#type-date_time\">date_time()</a></span></span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Reason = <span class=\"bold_code\"><a href=\"psi_element://file#type-posix\">posix()</a></span> | badarg</span></div>\n" +
        "</div></p>\n" +
        "<div class=\"REFBODY\"><p>\n" +
        "        <p>Changes the modification and access times of a file. See\n" +
        "          <span class=\"bold_code\"><a href=\"psi_element://file#write_file_info-2\">write_file_info/2</a></span>.</p>\n" +
        "      </p></div>\n" +
        "</body></html>\n",
      """
        -module(test).
        test() ->
            file:cha<caret>nge_time(foo, bar).
        """);
  }

  public void testLinkConverterErlRef() {
    // <a href="javascript:erlhref('$REL-PATH$','$APPLICATION$','$MODULE$.html#type-$TYPE$');">
    // <a href="javascript:erlhref('$REL-PATH$','$APPLICATION$','$MODULE$.html');">
    doTestExternalDoc(
      "<html>\n" +
        ErlangSdkDocProviderBase.HTTP_STYLE +
        "<body>\n" +
        "    <p><a name=\"path_script-3\"></a><span class=\"bold_code\">path_script(Path, Filename, Bindings) -&gt;<br>               {ok, Value, FullName} | {error, Reason}</span><br><div class=\"REFBODY\"><p>Types:</p>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Path = [Dir :: <span class=\"bold_code\"><a href=\"psi_element://file#type-name\">name()</a></span>]</span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Filename = <span class=\"bold_code\"><a href=\"psi_element://file#type-name\">name()</a></span></span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Bindings = <span class=\"bold_code\"><a href=\"psi_element://erl_eval#type-binding_struct\">erl_eval:binding_struct()</a></span></span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Value = term()</span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">FullName = <span class=\"bold_code\"><a href=\"psi_element://file#type-filename\">filename()</a></span></span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Reason = <span class=\"bold_code\"><a href=\"psi_element://file#type-posix\">posix()</a></span><br>       | badarg<br>       | terminated<br>       | system_limit<br>       | {Line :: integer(), Mod :: module(), Term :: term()}</span></div>\n" +
        "</div></p>\n" +
        "<div class=\"REFBODY\"><p>\n" +
        "        <p>The same as <span class=\"code\">path_script/2</span> but the variable bindings\n" +
        "          <span class=\"code\">Bindings</span> are used in the evaluation. See\n" +
        "          <span class=\"bold_code\"><a href=\"psi_element://erl_eval\">erl_eval(3)</a></span> about\n" +
        "          variable bindings.</p>\n" +
        "      </p></div>\n" +
        "</body></html>\n",
      """
        -module(test).
        test() ->
            file:pat<caret>h_script(1, 2, 3).
        """);
  }

  public void testLinkConverterErlRef2() {
    // <a href="javascript:erlhref('$REL-PATH$','$APPLICATION$','$MODULE$.html#$FUNCTION$-$ARITY$');">
    doTestExternalDoc(
      "<html>\n" +
        ErlangSdkDocProviderBase.HTTP_STYLE +
        "<body>\n" +
        "    <p><a name=\"read_line-1\"></a><span class=\"bold_code\">read_line(IoDevice) -&gt; {ok, Data} | eof | {error, Reason}</span><br><div class=\"REFBODY\"><p>Types:</p>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">IoDevice = <span class=\"bold_code\"><a href=\"psi_element://file#type-io_device\">io_device()</a></span> | atom()</span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Data = string() | binary()</span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Reason = <span class=\"bold_code\"><a href=\"psi_element://file#type-posix\">posix()</a></span> | badarg | terminated</span></div>\n" +
        "</div></p>\n" +
        "<div class=\"REFBODY\"><p>\n" +
        "        <p>Reads a line of bytes/characters from the file referenced by\n" +
        "          <span class=\"code\">IoDevice</span>. Lines are defined to be delimited by the linefeed (LF, <span class=\"code\">\\n</span>) character, but any carriage return (CR, <span class=\"code\">\\r</span>) followed by a newline is also treated as a single LF character (the carriage return is silently ignored). The line is returned <strong>including</strong> the LF, but excluding any CR immediately followed by a LF. This behaviour is consistent with the behaviour of <span class=\"bold_code\"><a href=\"psi_element://io#get_line-2\">io:get_line/2</a></span>. If end of file is reached without any LF ending the last line, a line with no trailing LF is returned.</p>\n" +
        "\t  <p>The function can be used on files opened in <span class=\"code\">raw</span> mode. It is however inefficient to use it on <span class=\"code\">raw</span> files if the file is not opened with the option <span class=\"code\">{read_ahead, Size}</span> specified, why combining <span class=\"code\">raw</span> and <span class=\"code\">{read_ahead, Size}</span> is highly recommended when opening a text file for raw line oriented reading.</p> \n" +
        "\t  <p>If <span class=\"code\">encoding</span> is set to something else than <span class=\"code\">latin1</span>, the <span class=\"code\">read_line/1</span> call will fail if the data contains characters larger than 255, why the <span class=\"bold_code\"><a href=\"psi_element://io\">io(3)</a></span> module is to be preferred when reading such a file.</p> \n" +
        "\t  <p>The function returns:</p>\n" +
        "        <dl>\n" +
        "          <dt><strong><span class=\"code\">{ok, Data}</span></strong></dt>\n" +
        "          <dd>\n" +
        "\t    <p>One line from the file is returned, including the trailing LF, but with CRLF sequences replaced by a single LF (see above).</p>\n" +
        "            <p>If the file was opened in binary mode, the read bytes are\n" +
        "              returned in a binary, otherwise in a list.</p>\n" +
        "          </dd>\n" +
        "          <dt><strong><span class=\"code\">eof</span></strong></dt>\n" +
        "          <dd>\n" +
        "            <p>Returned if end of file was reached\n" +
        "              before anything at all could be read.</p>\n" +
        "          </dd>\n" +
        "          <dt><strong><span class=\"code\">{error, Reason}</span></strong></dt>\n" +
        "          <dd>\n" +
        "            <p>An error occurred.</p>\n" +
        "          </dd>\n" +
        "        </dl>\n" +
        "        <p>Typical error reasons:</p>\n" +
        "        <dl>\n" +
        "          <dt><strong><span class=\"code\">ebadf</span></strong></dt>\n" +
        "          <dd>\n" +
        "            <p>The file is not opened for reading.</p>\n" +
        "          </dd>\n" +
        "          <dt><strong><span class=\"code\">{no_translation, unicode, latin1}</span></strong></dt>\n" +
        "          <dd>\n" +
        "            <p>The file is was opened with another <span class=\"code\">encoding</span> than <span class=\"code\">latin1</span> and the data on the file can not be translated to the byte-oriented data that this function returns.</p>\n" +
        "          </dd>\n" +
        "        </dl>\n" +
        "      </p></div>\n" +
        "</body></html>\n",
      """
        -module(test).
        test() ->
            file:rea<caret>d_line(1).
        """);
  }

  public void testLinkConverterInModule() {
    // <a href="$MODULE$.html#$FUNCTION$-$ARITY$">
    // <a href="$MODULE$.html#type-$TYPE$">
    doTestExternalDoc(
      "<html>\n" +
        ErlangSdkDocProviderBase.HTTP_STYLE +
        "<body>\n" +
        "    <p><a name=\"sendfile-5\"></a><span class=\"bold_code\">sendfile(RawFile, Socket, Offset, Bytes, Opts) -&gt;<br>            {ok, integer() &gt;= 0} |<br>            {error, <span class=\"bold_code\"><a href=\"psi_element://inet#type-posix\">inet:posix()</a></span> | closed | badarg | not_owner}</span><br><div class=\"REFBODY\"><p>Types:</p>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">RawFile = <span class=\"bold_code\"><a href=\"psi_element://file#type-fd\">file:fd()</a></span></span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Socket = <span class=\"bold_code\"><a href=\"psi_element://inet#type-socket\">inet:socket()</a></span></span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Offset = Bytes = integer() &gt;= 0</span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\"></span></div>\n" +
        "<div class=\"REFTYPES\"><span class=\"bold_code\">Opts = [<span class=\"bold_code\"><a href=\"psi_element://file#type-sendfile_option\">sendfile_option()</a></span>]</span></div>\n" +
        "</div></p>\n" +
        "<div class=\"REFBODY\"><p>\n" +
        "        <p>Sends <span class=\"code\">Bytes</span> from the file\n" +
        "        referenced by <span class=\"code\">RawFile</span> beginning at <span class=\"code\">Offset</span> to\n" +
        "        <span class=\"code\">Socket</span>.\n" +
        "        Returns <span class=\"code\">{ok, BytesSent}</span> if successful,\n" +
        "        otherwise <span class=\"code\">{error, Reason}</span>. If <span class=\"code\">Bytes</span> is set to\n" +
        "\t0 all data after the given <span class=\"code\">Offset</span> is sent.</p>\n" +
        "\t<p>The file used must be opened using the raw flag, and the process\n" +
        "\tcalling sendfile must be the controlling process of the socket.\n" +
        "\tSee <span class=\"bold_code\"><a href=\"psi_element://gen_tcp#controlling_process-2\">gen_tcp:controlling_process/2</a></span></p>\n" +
        "\t<p>If the OS used does not support sendfile, an Erlang fallback\n" +
        "\tusing file:read and gen_tcp:send is used.</p>\n" +
        "\t<p>The option list can contain the following options:\n" +
        "\t<dl>\n" +
        "          <dt><strong><span class=\"code\">chunk_size</span></strong></dt>\n" +
        "          <dd>The chunk size used by the erlang fallback to send\n" +
        "\t  data. If using the fallback, this should be set to a value\n" +
        "\t  which comfortably fits in the systems memory. Default is 20 MB.</dd>\n" +
        "\t</dl>\n" +
        "\t</p>\n" +
        "\t<p>On operating systems with thread support, it is recommended to use\n" +
        "\tasync threads. See the command line flag\n" +
        "\t<span class=\"code\">+A</span> in <span class=\"bold_code\"><a href=\"psi_element://erl\">erl(1)</a></span>. If it is not\n" +
        "\tpossible to use async threads for sendfile, it is recommended to use\n" +
        "\ta relatively small value for the send buffer on the socket. Otherwise\n" +
        "\tthe Erlang VM might loose some of its soft realtime guarantees.\n" +
        "\tWhich size to use depends on the OS/hardware and the requirements\n" +
        "\tof the application.</p>\n" +
        "      </p></div>\n" +
        "</body></html>\n",
      """
        -module(test).
        test() ->
            file:sen<caret>dfile(1,2,3,4,5).
        """);
  }

  public void testLinkConverterWithLineBreak() {
    doTestExternalDoc(
      "<html>\n" +
        ErlangSdkDocProviderBase.HTTP_STYLE +
        "<body>\n" +
        "  <h3>MODULE</h3><div class=\"REFBODY\">erl_eval</div>\n" +
        "  <h3>MODULE SUMMARY</h3>\n" +
        "<div class=\"REFBODY\">The Erlang Meta Interpreter</div>\n" +
        "  <h3>DESCRIPTION</h3>\n" +
        "<div class=\"REFBODY\"><p>\n" +
        "    <p>This module provides an interpreter for Erlang expressions. The\n" +
        "      expressions are in the abstract syntax as returned by\n" +
        "      <span class=\"bold_code\"><a href=\"psi_element://erl_parse\"><span class=\"code\">erl_parse</span></a></span>,\n" +
        // Link to module `io` is multi-line
        "      the Erlang parser, or <span class=\"bold_code\"><a href=\"psi_element://io\">\n" +
        "      <span class=\"code\">io</span></a></span>.</p>\n" +
        "  </p></div>\n" +
        "  <h3>DATA TYPES</h3>\n" +
        "    <p>\n" +
        "      <span class=\"bold_code\"><a name=\"type-bindings\">bindings()</a> = [{<span class=\"bold_code\"><a href=\"psi_element://erl_eval#type-name\">name()</a></span>, <span class=\"bold_code\"><a href=\"psi_element://erl_eval#type-value\">value()</a></span>}]</span><br></p>\n" +
        "    <p>\n" +
        "      <span class=\"bold_code\"><a name=\"type-binding_struct\">binding_struct()</a> = <span class=\"bold_code\"><a href=\"psi_element://orddict#type-orddict\">orddict:orddict()</a></span></span><br></p>\n" +
        "<div class=\"REFBODY\"><p><p>A binding structure.</p></p></div>\n" +
        "    <p>\n" +
        "      <span class=\"bold_code\"><a name=\"type-expression\">expression()</a> = <span class=\"bold_code\"><a href=\"psi_element://erl_parse#type-abstract_expr\">erl_parse:abstract_expr()</a></span></span><br></p>\n" +
        "    <p>\n" +
        "      <span class=\"bold_code\"><a name=\"type-expressions\">expressions()</a> = [<span class=\"bold_code\"><a href=\"psi_element://erl_parse#type-abstract_expr\">erl_parse:abstract_expr()</a></span>]</span><br></p>\n" +
        "<div class=\"REFBODY\"><p><p>As returned by <span class=\"bold_code\"><a href=\"psi_element://erl_parse#parse_exprs-1\">\n" +
        "        <span class=\"code\">erl_parse:parse_exprs/1</span></a></span> or\n" +
        "        <span class=\"bold_code\"><a href=\"psi_element://io#parse_erl_exprs-2\">\n" +
        "        <span class=\"code\">io:parse_erl_exprs/2</span></a></span>.</p></p></div>\n" +
        "    <p>\n" +
        "      <span class=\"bold_code\"><a name=\"type-expression_list\">expression_list()</a> = [<span class=\"bold_code\"><a href=\"psi_element://erl_eval#type-expression\">expression()</a></span>]</span><br></p>\n" +
        "    <p>\n" +
        "      <span class=\"bold_code\"><a name=\"type-func_spec\">func_spec()</a> = {Module :: module(), Function :: atom()}<br>            | function()</span><br></p>\n" +
        "    <p>\n" +
        "      <span class=\"bold_code\"><a name=\"type-lfun_eval_handler\">lfun_eval_handler()</a> = <br>    fun((Name :: atom(),<br>         Arguments :: <span class=\"bold_code\"><a href=\"psi_element://erl_eval#type-expression_list\">expression_list()</a></span>,<br>         Bindings :: <span class=\"bold_code\"><a href=\"psi_element://erl_eval#type-binding_struct\">binding_struct()</a></span>) -&gt;<br>            {value,<br>             Value :: <span class=\"bold_code\"><a href=\"psi_element://erl_eval#type-value\">value()</a></span>,<br>             NewBindings :: <span class=\"bold_code\"><a href=\"psi_element://erl_eval#type-binding_struct\">binding_struct()</a></span>})</span><br></p>\n" +
        "    <p>\n" +
        "      <span class=\"bold_code\"><a name=\"type-lfun_value_handler\">lfun_value_handler()</a> = <br>    fun((Name :: atom(), Arguments :: [term()]) -&gt;<br>            Value :: <span class=\"bold_code\"><a href=\"psi_element://erl_eval#type-value\">value()</a></span>)</span><br></p>\n" +
        "    <p>\n" +
        "      <span class=\"bold_code\"><a name=\"type-local_function_handler\">local_function_handler()</a> = {value, <span class=\"bold_code\"><a href=\"psi_element://erl_eval#type-lfun_value_handler\">lfun_value_handler()</a></span>}<br>                         | {eval, <span class=\"bold_code\"><a href=\"psi_element://erl_eval#type-lfun_eval_handler\">lfun_eval_handler()</a></span>}<br>                         | none</span><br></p>\n" +
        "<div class=\"REFBODY\"><p><p>Further described\n" +
        "        <span class=\"bold_code\"><a href=\"psi_element://erl_eval#local_function_handler\">below.</a></span></p>\n" +
        "      </p></div>\n" +
        "    <p>\n" +
        "      <span class=\"bold_code\"><a name=\"type-name\">name()</a> = term()</span><br></p>\n" +
        "    <p>\n" +
        "      <span class=\"bold_code\"><a name=\"type-nlfun_handler\">nlfun_handler()</a> = <br>    fun((FuncSpec :: <span class=\"bold_code\"><a href=\"psi_element://erl_eval#type-func_spec\">func_spec()</a></span>, Arguments :: [term()]) -&gt; term())</span><br></p>\n" +
        "    <p>\n" +
        "      <span class=\"bold_code\"><a name=\"type-non_local_function_handler\">non_local_function_handler()</a> = {value, <span class=\"bold_code\"><a href=\"psi_element://erl_eval#type-nlfun_handler\">nlfun_handler()</a></span>} | none</span><br></p>\n" +
        "<div class=\"REFBODY\"><p><p>Further described\n" +
        "        <span class=\"bold_code\"><a href=\"psi_element://erl_eval#non_local_function_handler\">below.</a></span></p>\n" +
        "      </p></div>\n" +
        "    <p>\n" +
        "      <span class=\"bold_code\"><a name=\"type-value\">value()</a> = term()</span><br></p>\n" +
        "  \n" +
        "</body></html>\n",
      """
        -module(test).
        test() ->
            erl<caret>_eval:expr(1, 2).
        """);
  }

  public void testMacroDoc() {
    doTestGenerateDoc("<pre>-define(INC(X), X + 1).<br/><br/><b>Comment:</b><br/> Adds one.<br/> Second line.<br/><br/>" +
                      "<b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        %% Adds one.
                        %% Second line.
                        -define(INC(X), X + 1).
                        test() -> ?IN<caret>C(1).
                        """);
  }

  public void testMacroDocEscapesBody() {
    doTestGenerateDoc("<pre>-define(BIN, &lt;&lt;&quot;a&amp;b&quot;&gt;&gt;).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -define(BIN, <<"a&b">>).
                        test() -> ?B<caret>IN.
                        """);
  }

  public void testMacroDocIgnoresTrailingCommentOfPreviousForm() {
    doTestGenerateDoc("<pre>-define(B, 2).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -define(A, 1). % about A
                        -define(B, 2).
                        test() -> ?<caret>B.
                        """);
  }

  public void testMacroDocFromInclude() {
    myFixture.addFileToProject("inc.hrl", """
      %% Answer.
      -define(ANSWER, 42).
      """);
    doTestGenerateDoc("<pre>-define(ANSWER, 42).<br/><br/><b>Comment:</b><br/> Answer.<br/><br/><b>Defined in:</b> inc.hrl</pre>",
                      """
                        -module(test).
                        -include("inc.hrl").
                        test() -> ?ANS<caret>WER.
                        """);
  }

  public void testMacroDocPicksArityOfUse() {
    doTestGenerateDoc("<pre>-define(M(X, Y), X + Y).<br/><br/><b>Comment:</b><br/> two<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        %% one
                        -define(M(X), X).
                        %% two
                        -define(M(X, Y), X + Y).
                        test() -> ?<caret>M(1, 2).
                        """);
  }

  public void testMacroDocPicksFunctionMacroOverConstant() {
    doTestGenerateDoc("<pre>-define(C(X), {c, X}).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -define(C, 0).
                        -define(C(X), {c, X}).
                        test() -> ?<caret>C(1).
                        """);
  }

  public void testMacroDocPicksConstantWithoutArguments() {
    doTestGenerateDoc("<pre>-define(C, 0).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -define(C(X), {c, X}).
                        -define(C, 0).
                        test() -> ?<caret>C.
                        """);
  }

  public void testMacroDocRedefinedAfterUndef() {
    doTestGenerateDoc("<pre>-define(X, 2).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -define(X, 1).
                        -undef(X).
                        -define(X, 2).
                        test() -> ?<caret>X.
                        """);
  }

  public void testMacroDocShowsEveryConditionalDefinition() {
    doTestGenerateDoc("<pre>-define(D, 1).<br/><br/><b>Defined in:</b> test.erl</pre>" +
                      "<pre>-define(D, 2).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -ifdef(TEST).
                        -define(D, 1).
                        -else.
                        -define(D, 2).
                        -endif.
                        test() -> ?<caret>D.
                        """);
  }

  public void testMacroDocIgnoresCommentAfterBlankLine() {
    doTestGenerateDoc("<pre>-define(A, 1).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        %% Licensed under the Apache License, Version 2.0 (the "License");
                        %% you may not use this file except in compliance with the License.

                        -module(test).
                        %% Section

                        -define(A, 1).
                        test() -> ?<caret>A.
                        """);
  }

  public void testMacroDocIgnoresBanner() {
    doTestGenerateDoc("<pre>-define(A, 1).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        %%%===================================================================
                        %%% Macros
                        %%%===================================================================
                        -define(A, 1).
                        test() -> ?<caret>A.
                        """);
  }

  public void testMacroDocIgnoresCommentedOutCode() {
    doTestGenerateDoc("<pre>-define(A, 1).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        %-define(A, 2).
                        -define(A, 1).
                        test() -> ?<caret>A.
                        """);
  }

  public void testMacroDocPicksArityAcrossIncludes() {
    myFixture.addFileToProject("a.hrl", """
      %% a one
      -define(M(X), X).
      """);
    myFixture.addFileToProject("b.hrl", """
      -define(M(X, Y), X + Y).
      """);
    doTestGenerateDoc("<pre>-define(M(X, Y), X + Y).<br/><br/><b>Defined in:</b> b.hrl</pre>",
                      """
                        -module(test).
                        -include("a.hrl").
                        -include("b.hrl").
                        test() -> ?<caret>M(1, 2).
                        """);
    doTestGenerateDoc("<pre>-define(M(X), X).<br/><br/><b>Comment:</b><br/> a one<br/><br/><b>Defined in:</b> a.hrl</pre>",
                      """
                        -module(test).
                        -include("a.hrl").
                        -include("b.hrl").
                        test() -> ?<caret>M(1).
                        """);
  }

  public void testMacroDocIgnoresRedefinitionAfterUse() {
    myFixture.addFileToProject("a.hrl", """
      -define(Z, 1).
      """);
    doTestGenerateDoc("<pre>-define(Z, 1).<br/><br/><b>Defined in:</b> a.hrl</pre>",
                      """
                        -module(test).
                        -include("a.hrl").
                        test() -> ?<caret>Z.
                        -undef(Z).
                        -define(Z, 2).
                        """);
  }

  public void testMacroDocSkipsGuardedDefaultAfterInclude() {
    myFixture.addFileToProject("a.hrl", """
      -define(T, 5000).
      """);
    doTestGenerateDoc("<pre>-define(T, 5000).<br/><br/><b>Defined in:</b> a.hrl</pre>",
                      """
                        -module(test).
                        -include("a.hrl").
                        -ifndef(T).
                        -define(T, 1000).
                        -endif.
                        test() -> ?<caret>T.
                        """);
  }

  public void testMacroDocPicksIncludeAfterLocalUndef() {
    myFixture.addFileToProject("a.hrl", """
      -define(W, 1).
      """);
    doTestGenerateDoc("<pre>-define(W, 1).<br/><br/><b>Defined in:</b> a.hrl</pre>",
                      """
                        -module(test).
                        -define(W, 0).
                        -undef(W).
                        -include("a.hrl").
                        test() -> ?<caret>W.
                        """);
  }

  public void testMacroDocWithUnbalancedEndifInIncludedHeader() {
    myFixture.addFileToProject("a.hrl", """
      -endif.
      """);
    doTestGenerateDoc("<pre>-define(X, 1).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -export([f/0]).
                        -include("a.hrl").
                        -define(X, 1).
                        f() -> ?<caret>X.
                        """);
  }

  public void testMacroDocKeepsConditionAroundIncludeOfHeaderWithUnbalancedEndif() {
    myFixture.addFileToProject("a.hrl", """
      -endif.
      """);
    doTestGenerateDoc("<pre>-define(X, 1).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -export([f/0]).
                        -define(X, 1).
                        -ifdef(X).
                        -include("a.hrl").
                        -else.
                        -undef(X).
                        -define(X, 2).
                        -endif.
                        f() -> ?<caret>X.
                        """);
  }

  public void testMacroDocDropsConditionsLeftOpenInIncludedHeader() {
    myFixture.addFileToProject("a.hrl", """
      -ifndef(X).
      -ifndef(X).
      """);
    doTestGenerateDoc("<pre>-define(X, 2).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -export([f/0]).
                        -define(X, 1).
                        -include("a.hrl").
                        -undef(X).
                        -define(X, 2).
                        f() -> ?<caret>X.
                        """);
  }

  public void testMacroDocFollowsUndefInInclude() {
    myFixture.addFileToProject("a.hrl", """
      -define(U, 1).
      -undef(U).
      -define(U, 2).
      """);
    doTestGenerateDoc("<pre>-define(U, 2).<br/><br/><b>Defined in:</b> a.hrl</pre>",
                      """
                        -module(test).
                        -include("a.hrl").
                        test() -> ?<caret>U.
                        """);
  }

  public void testMacroDocInCompletionOfOtherName() {
    myFixture.configureByText("test.erl", """
      -module(test).
      -define(ABC(X), X).
      -define(ABD, 1).
      f() -> ?A<caret>B(1, 2).
      """);
    PsiElement originalElement = myFixture.getFile().findElementAt(myFixture.getEditor().getCaretModel().getOffset());
    LookupElement[] items = myFixture.completeBasic();
    assertNotNull(items);
    List<String> docs = new ArrayList<>();
    for (LookupElement item : items) {
      if (item.getPsiElement() instanceof ErlangMacrosDefinition) {
        docs.add(myErlangDocProvider.generateDoc(item.getPsiElement(), originalElement));
      }
    }
    assertSameElements(docs,
                       "<pre>-define(ABC(X), X).<br/><br/><b>Defined in:</b> test.erl</pre>",
                       "<pre>-define(ABD, 1).<br/><br/><b>Defined in:</b> test.erl</pre>");
  }

  public void testMacroDocCountsArgumentsWithGuard() {
    doTestGenerateDoc("<pre>-define(G(X, Y), case 1 of X -&gt; Y end).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -define(G(X), X).
                        -define(G(X, Y), case 1 of X -> Y end).
                        test() -> ?<caret>G(A when A > 0, ok).
                        """);
  }

  public void testMacroDocCountsArgumentsAfterString() {
    doTestGenerateDoc("<pre>-define(S(X, Y), X Y).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -define(S(X), X).
                        -define(S(X, Y), X Y).
                        test() -> "a" ?<caret>S("b", "c").
                        """);
  }

  public void testMacroDocCountsArgumentsWithRecordField() {
    String twoArguments = "<pre>-define(M(X, Y), {two, X, Y}).<br/><br/><b>Defined in:</b> test.erl</pre>";
    doTestGenerateDoc(twoArguments, macroOverloadsWithUse("?<caret>M(R#r.a, 2)"));
    doTestGenerateDoc(twoArguments, macroOverloadsWithUse("?<caret>M(#r.a, 2)"));
  }

  public void testMacroDocCountsRecordFieldAsOneArgument() {
    doTestGenerateDoc("<pre>-define(N(X), {one, X}).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -record(r, {a}).
                        -define(N, c).
                        -define(N(X), {one, X}).
                        test(R) -> ?<caret>N(R#r.a).
                        """);
  }

  public void testMacroDocCountsArgumentsWithNamedFun() {
    doTestGenerateDoc("<pre>-define(M(X, Y), {two, X, Y}).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      macroOverloadsWithUse("?<caret>M(fun F(0) -> 0; F(N) -> F(N - 1) end, 2)"));
  }

  public void testMacroDocCountsArgumentsWithQuotedKeyword() {
    doTestGenerateDoc("<pre>-define(M(X, Y), {two, X, Y}).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      macroOverloadsWithUse("?<caret>M('end', 1)"));
  }

  public void testMacroDocShowsEveryDefinitionUnderIfElifElse() {
    doTestGenerateDoc("<pre>-define(V, 1).<br/><br/><b>Defined in:</b> test.erl</pre>" +
                      "<pre>-define(V, 2).<br/><br/><b>Defined in:</b> test.erl</pre>" +
                      "<pre>-define(V, 3).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -if(?OTP_RELEASE >= 27).
                        -define(V, 1).
                        -elif(?OTP_RELEASE >= 25).
                        -define(V, 2).
                        -else.
                        -define(V, 3).
                        -endif.
                        test() -> ?<caret>V.
                        """);
  }

  public void testMacroDocSkipsElifAfterTakenIfdef() {
    doTestGenerateDoc("<pre>-define(V, 0).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -define(V, 0).
                        -ifdef(V).
                        -define(W, 1).
                        -elif(?OTP_RELEASE >= 21).
                        -undef(V).
                        -define(V, 2).
                        -endif.
                        test() -> ?<caret>V.
                        """);
  }

  public void testMacroDocPicksElseOfIfdefOfUndefinedMacro() {
    doTestGenerateDoc("<pre>-define(N, 2).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -ifdef(N).
                        -define(N, 1).
                        -else.
                        -define(N, 2).
                        -endif.
                        test() -> ?<caret>N.
                        """);
  }

  public void testMacroDocKeepsConditionalDefinitionBeforeIfndef() {
    doTestGenerateDoc("<pre>-define(N, 1).<br/><br/><b>Defined in:</b> test.erl</pre>" +
                      "<pre>-define(N, 2).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -ifdef(TEST).
                        -define(N, 1).
                        -endif.
                        -ifndef(N).
                        -define(N, 2).
                        -endif.
                        test() -> ?<caret>N.
                        """);
  }

  public void testMacroDocOfUseWithUnclosedArgumentsAtEndOfFile() {
    doTestGenerateDoc("<pre>-define(M(X), {one, X}).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -define(M(X), {one, X}).
                        -define(M(X, Y), {two, X, Y}).
                        test() -> ?<caret>M(1, 2""");
  }

  public void testMacroDocOfUseWithUnclosedArgumentsBeforeNextForm() {
    doTestGenerateDoc("<pre>-define(M(X), {one, X}).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      """
                        -module(test).
                        -define(M(X), {one, X}).
                        -define(M(X, Y), {two, X, Y}).
                        test() -> ?<caret>M(1, 2.
                        other() -> ok.
                        """);
  }

  public void testMacroDocCountsTupleWithCommaAsOneArgument() {
    doTestGenerateDoc("<pre>-define(M(X), {one, X}).<br/><br/><b>Defined in:</b> test.erl</pre>",
                      macroOverloadsWithUse("?<caret>M({1, 2})"));
  }

  private static String macroOverloadsWithUse(@NotNull String use) {
    return """
      -module(test).
      -record(r, {a}).
      -define(M(X), {one, X}).
      -define(M(X, Y), {two, X, Y}).
      test(R) -> %s.
      """.formatted(use);
  }

  public void testMacroDocInCompletionOfSameName() {
    myFixture.configureByText("test.erl", """
      -module(test).
      -define(ABC(X), X).
      -define(ABC(X, Y), Y).
      -define(ABD, 1).
      f() -> ?AB<caret>C(1, 2).
      """);
    PsiElement originalElement = myFixture.getFile().findElementAt(myFixture.getEditor().getCaretModel().getOffset());
    LookupElement[] items = myFixture.completeBasic();
    assertNotNull(items);
    List<String> docs = new ArrayList<>();
    for (LookupElement item : items) {
      if (item.getPsiElement() instanceof ErlangMacrosDefinition) {
        docs.add(myErlangDocProvider.generateDoc(item.getPsiElement(), originalElement));
      }
    }
    assertSameElements(docs,
                       "<pre>-define(ABC(X), X).<br/><br/><b>Defined in:</b> test.erl</pre>",
                       "<pre>-define(ABC(X, Y), Y).<br/><br/><b>Defined in:</b> test.erl</pre>",
                       "<pre>-define(ABD, 1).<br/><br/><b>Defined in:</b> test.erl</pre>");
  }

  public void testResolveLinkModule() {
    PsiElement psiElement = myErlangDocProvider.getDocumentationElementForLink(getPsiManager(), "file", null);
    assertTrue("Not a module: " + psiElement, psiElement instanceof ErlangModule);
  }

  public void testResolveLinkFunction() {
    PsiElement psiElement = myErlangDocProvider.getDocumentationElementForLink(getPsiManager(), "file#read_line-1", null);
    assertTrue("Not a function: " + psiElement, psiElement instanceof ErlangFunction);
  }

  public void testResolveModernLinkFunction() {
    PsiElement psiElement = myErlangDocProvider.getDocumentationElementForLink(getPsiManager(), "file#read_line/1", null);
    assertTrue("Not a function: " + psiElement, psiElement instanceof ErlangFunction);
  }

  public void testResolveModernLinkType() {
    PsiElement psiElement = myErlangDocProvider.getDocumentationElementForLink(getPsiManager(), "file#t:filename/0", null);
    assertTrue("Not a type: " + psiElement, psiElement instanceof ErlangTypeDefinition);
  }

  public void testResolveModernLinkTypeWithArity() {
    myFixture.addFileToProject("trees.erl", """
      -module(trees).
      -export_type([tree/0, tree/1]).
      -type tree() :: tree(term()).
      -type tree(T) :: nil | {node, T, tree(T), tree(T)}.
      """);
    PsiElement psiElement = myErlangDocProvider.getDocumentationElementForLink(getPsiManager(), "trees#t:tree/1", null);
    assertTrue("Not a type: " + psiElement, psiElement instanceof ErlangTypeDefinition);
    assertEquals(1, ((ErlangTypeDefinition) psiElement).getArity());
  }

  public void testResolveModernLinkTypeWithUnknownArity() {
    myFixture.addFileToProject("trees.erl", """
      -module(trees).
      -export_type([tree/1]).
      -type tree(T) :: nil | {node, T, tree(T), tree(T)}.
      """);
    PsiElement psiElement = myErlangDocProvider.getDocumentationElementForLink(getPsiManager(), "trees#t:tree/0", null);
    assertTrue("Not a type: " + psiElement, psiElement instanceof ErlangTypeDefinition);
    assertEquals(1, ((ErlangTypeDefinition) psiElement).getArity());
  }

  public void testResolveModernLinkTypeWithOutOfRangeArity() {
    PsiElement psiElement = myErlangDocProvider.getDocumentationElementForLink(getPsiManager(), "file#t:filename/99999999999", null);
    assertTrue("Not a type: " + psiElement, psiElement instanceof ErlangTypeDefinition);
  }

  public void testResolveModernLinkFunctionWithOutOfRangeArity() {
    PsiElement psiElement = myErlangDocProvider.getDocumentationElementForLink(getPsiManager(), "file#read_line/99999999999", null);
    assertTrue("Not a module: " + psiElement, psiElement instanceof ErlangModule);
  }

  public void testResolveLinkFunctionWithOutOfRangeArity() {
    PsiElement psiElement = myErlangDocProvider.getDocumentationElementForLink(getPsiManager(), "file#read_line-99999999999", null);
    assertTrue("Not a module: " + psiElement, psiElement instanceof ErlangModule);
  }

  public void testResolveModernLinkFunctionWithArityJustAboveIntRange() {
    PsiElement psiElement = myErlangDocProvider.getDocumentationElementForLink(getPsiManager(), "file#read_line/2147483648", null);
    assertTrue("Not a module: " + psiElement, psiElement instanceof ErlangModule);
  }

  public void testResolveLinkUnknownAnchor() {
    PsiElement psiElement = myErlangDocProvider.getDocumentationElementForLink(getPsiManager(), "file#module-error-information", null);
    assertTrue("Not a module: " + psiElement, psiElement instanceof ErlangModule);
  }

  public void testResolveLinkType() {
    PsiElement psiElement = myErlangDocProvider.getDocumentationElementForLink(getPsiManager(), "file#type-filename", null);
    assertTrue("Not a type: " + psiElement, psiElement instanceof ErlangTypeDefinition);
  }

  public void testQuickNavigateInfoLocalFunctionWithSpec() {
    doTestQuickNavigateInfo("test:foo/1<br/>-spec foo(integer()) -&gt; ok.",
                            """
                              -module(test).
                              -spec foo(integer()) -> ok.
                              foo(_) -> ok.
                              bar() -> fo<caret>o(1).
                              """);
  }

  public void testQuickNavigateInfoLocalFunctionWithoutSpec() {
    doTestQuickNavigateInfo("test:foo/0",
                            """
                              -module(test).
                              foo() -> ok.
                              bar() -> fo<caret>o().
                              """);
  }

  public void testQuickNavigateInfoQuotedFunctionName() {
    doTestQuickNavigateInfo("test:&#39;my-foo&#39;/0",
                            """
                              -module(test).
                              'my-foo'() -> ok.
                              bar() -> 'my-f<caret>oo'().
                              """);
  }

  public void testQuickNavigateInfoSdkFunction() {
    doTestQuickNavigateInfo("lists:foreach/2<br/>" +
                            "-spec foreach(Fun, List) -&gt; ok when<br/>" +
                            "      Fun :: fun((Elem :: T) -&gt; term()),<br/>" +
                            "      List :: [T],<br/>" +
                            "      T :: term().",
                            """
                              -module(test).
                              test() ->
                                  lists:for<caret>each(foo, bar).
                              """);
  }

  public void testQuickNavigateInfoCtrlHover() {
    myFixture.configureByText("test.erl", """
      -module(test).
      -spec foo(integer()) -> ok.
      foo(_) -> ok.
      bar() -> fo<caret>o(1).
      """);
    assertEquals("test:foo/1<br/>-spec foo(integer()) -&gt; ok.",
                 CtrlMouseHandler.getGoToDeclarationOrUsagesText(myFixture.getEditor()));
  }

  public void testQuickNavigateInfoNotFunction() {
    PsiElement element = resolveElementAtCaret("""
                                                 -module(test).
                                                 test() ->
                                                     lis<caret>ts:foreach(foo, bar).
                                                 """);
    assertNull(myErlangDocProvider.getQuickNavigateInfo(element, null));
  }

  public void testFunctionDocKeepsAngleBracketsOfSpec() {
    doTestGenerateDoc("<pre><b>Specification:</b><br/> run(&#39;&lt;html&gt;&#39;) -&gt; ok<br/><br/></pre>",
                      """
                        -module(m).
                        -export([run/1, demo/0]).

                        -spec run('<html>') -> ok.
                        run('<html>') -> ok.

                        demo() -> r<caret>un('<html>').
                        """);
  }

  public void testFunctionDocEscapesBinaryTypesAndEntitiesInSpec() {
    doTestGenerateDoc("<pre><b>Specification:</b><br/> pack(Data) -&gt; &lt;&lt;_:8, _:_*8&gt;&gt; when\n" +
                      "    Data :: &#39;a&amp;&quot;b&quot;&lt;c&gt;&#39; | &lt;&lt;_:_*8&gt;&gt;<br/><br/>" +
                      "<b>Comment:</b><br/> Packs &lt;Data&gt;.</pre>",
                      """
                        -module(m).
                        -export([pack/1, demo/0]).

                        %% Packs <Data>.
                        -spec pack(Data) -> <<_:8, _:_*8>> when
                            Data :: 'a&"b"<c>' | <<_:_*8>>.
                        pack(_) -> <<0>>.

                        demo() -> pa<caret>ck(<<>>).
                        """);
  }

  public void testFunctionDocKeepsAngleBracketsOfComment() {
    PsiElement element = resolveElementAtCaret("""
                                                 -module(frame).
                                                 -export([pack/1, demo/0]).

                                                 %% Packs Data as <<Len:16, Data/binary>>.
                                                 pack(Data) -> <<(byte_size(Data)):16, Data/binary>>.

                                                 demo() -> pa<caret>ck(<<"abc">>).
                                                 """);
    assertEquals("<pre><b>Comment:</b><br/> Packs Data as &lt;&lt;Len:16, Data/binary&gt;&gt;.</pre>",
                 myErlangDocProvider.generateDoc(element, null));
  }

  public void testFunctionDocKeepsPlaceholdersAndTagsOfComment() {
    PsiElement element = resolveElementAtCaret("""
                                                 -module(cli).
                                                 -export([run/1, demo/0]).

                                                 %% @doc Usage: run <file> [<options>] & more.
                                                 run(Args) -> Args.

                                                 demo() -> r<caret>un([]).
                                                 """);
    assertEquals("<pre><b>Comment:</b><br/> <b>@doc</b> Usage: run &lt;file&gt; [&lt;options&gt;] &amp; more.</pre>",
                 myErlangDocProvider.generateDoc(element, null));
  }

  public void testModuleDocKeepsAngleBracketsOfComment() {
    myFixture.configureByText("frame.erl", """
      %%% Frames are <<Len:16, Data/binary>>.
      -module(frame).
      """);
    PsiElement element = myFixture.configureByText("test.erl", """
      -module(test).
      demo() -> fra<caret>me:pack(<<>>).
      """).findReferenceAt(myFixture.getEditor().getCaretModel().getOffset()).resolve();
    assertInstanceOf(element, ErlangModule.class);
    assertEquals("<pre> Frames are &lt;&lt;Len:16, Data/binary&gt;&gt;.</pre>",
                 myErlangDocProvider.generateDoc(element, null));
  }

  public void testFunctionDocIgnoresFileHeaderComment() {
    doTestGenerateDoc("<pre></pre>",
                      """
                        %% Copyright (c) 2020 Acme. All rights reserved.
                        -module(m).
                        -export([start/0, f/0]).
                        start() -> ok.
                        f() -> sta<caret>rt().
                        """);
  }

  public void testFunctionDocIgnoresCommentOfRecordAbove() {
    doTestGenerateDoc("<pre></pre>",
                      """
                        -module(m).
                        -export([foo/0, bar/0]).
                        foo() -> ba<caret>r().
                        %% The state of the server.
                        -record(state, {n}).
                        bar() -> #state{n = 1}.
                        """);
  }

  public void testFunctionDocShowsCommentDirectlyAbove() {
    doTestGenerateDoc("<pre><b>Comment:</b><br/> Starts it.</pre>",
                      """
                        -module(m).
                        -export([start/0, f/0]).
                        %% Starts it.
                        start() -> ok.
                        f() -> sta<caret>rt().
                        """);
  }

  public void testFunctionDocShowsCommentAboveSpec() {
    doTestGenerateDoc("<pre><b>Specification:</b><br/> start() -&gt; ok<br/><br/><b>Comment:</b><br/> Starts it.<br/> More.</pre>",
                      """
                        %% Copyright (c) 2020 Acme. All rights reserved.
                        -module(m).
                        -export([start/0, f/0]).
                        %% Starts it.
                        %% More.
                        -spec start() -> ok.
                        start() -> ok.
                        f() -> sta<caret>rt().
                        """);
  }

  public void testFunctionDocIgnoresCommentAboveDistantSpec() {
    doTestGenerateDoc("<pre><b>Specification:</b><br/> start() -&gt; ok<br/><br/></pre>",
                      """
                        -module(m).
                        -export([start/0, f/0]).
                        %% The state of the server.
                        -spec start() -> ok.
                        -record(state, {n}).
                        start() -> #state{n = 1}, ok.
                        f() -> sta<caret>rt().
                        """);
  }

  public void testFunctionDocShowsCommentAboveGroupedSpecs() {
    doTestGenerateDoc("<pre><b>Specification:</b><br/> foo(a) -&gt; ok<br/><br/><b>Comment:</b><br/> Does foo.</pre>",
                      """
                        -module(m).
                        -export([foo/1, foo/2, f/0]).
                        %% Does foo.
                        -spec foo(a) -> ok.
                        -spec foo(a, b) -> ok.
                        foo(A) -> foo(A, b).
                        foo(_A, _B) -> ok.
                        f() -> fo<caret>o(a).
                        """);
  }

  public void testFunctionDocShowsSpecOfSecondFunctionAfterGroupedSpecs() {
    doTestGenerateDoc("<pre><b>Specification:</b><br/> foo(a, b) -&gt; ok<br/><br/></pre>",
                      """
                        -module(m).
                        -export([foo/1, foo/2, f/0]).
                        -spec foo(a) -> ok.
                        -spec foo(a, b) -> ok.
                        foo(A) -> foo(A, b).
                        foo(_A, _B) -> ok.
                        f() -> fo<caret>o(a, b).
                        """);
  }

  public void testFunctionDocShowsSpecOfOwnConditionalDefinition() {
    doTestGenerateDocOfDefinition("<pre><b>Specification:</b><br/> foo() -&gt; b<br/><br/></pre>",
                      """
                        -module(m).
                        -export([foo/0, f/0]).
                        -ifdef(X).
                        -spec foo() -> a.
                        foo() -> a.
                        -else.
                        -spec foo() -> b.
                        fo<caret>o() -> b.
                        -endif.
                        """);
  }

  public void testFunctionDocShowsNoSpecOfOtherConditionalDefinition() {
    doTestGenerateDocOfDefinition("<pre></pre>",
                      """
                        -module(m).
                        -export([foo/0, f/0]).
                        -ifdef(X).
                        -spec foo() -> a.
                        foo() -> a.
                        -else.
                        fo<caret>o() -> b.
                        -endif.
                        """);
  }

  public void testFunctionDocShowsSpecOfFirstConditionalDefinition() {
    doTestGenerateDocOfDefinition("<pre><b>Specification:</b><br/> foo() -&gt; a<br/><br/></pre>",
                      """
                        -module(m).
                        -export([foo/0, f/0]).
                        -ifdef(X).
                        -spec foo() -> a.
                        fo<caret>o() -> a.
                        -else.
                        -spec foo() -> b.
                        foo() -> b.
                        -endif.
                        """);
  }

  public void testFunctionDocShowsSharedSpecAfterConditionalDefinitions() {
    doTestGenerateDocOfDefinition("<pre><b>Specification:</b><br/> foo() -&gt; a | b<br/><br/></pre>",
                                  """
                                    -module(m).
                                    -export([foo/0]).
                                    -ifdef(X).
                                    fo<caret>o() -> a.
                                    -else.
                                    foo() -> b.
                                    -endif.
                                    -spec foo() -> a | b.
                                    """);
  }

  public void testFunctionDocShowsFirstOfConditionalSpecsBeforeConditionalDefinitions() {
    doTestGenerateDocOfDefinition("<pre><b>Specification:</b><br/> foo() -&gt; a<br/><br/></pre>",
                                  """
                                    -module(m).
                                    -export([foo/0]).
                                    -ifdef(X).
                                    -spec foo() -> a.
                                    -else.
                                    -spec foo() -> b.
                                    -endif.
                                    -ifdef(X).
                                    fo<caret>o() -> a.
                                    -else.
                                    foo() -> b.
                                    -endif.
                                    """);
  }

  public void testFunctionDocShowsSpecCollectedAtTopOfModule() {
    doTestGenerateDoc("<pre><b>Specification:</b><br/> baz() -&gt; ok<br/><br/></pre>",
                      """
                        -module(m).
                        -export([foo/0, bar/0, baz/0, f/0]).
                        -spec foo() -> ok.
                        -spec bar() -> ok.
                        -spec baz() -> ok.
                        foo() -> ok.
                        bar() -> ok.
                        baz() -> ok.
                        f() -> ba<caret>z().
                        """);
  }

  public void testFunctionDocShowsSpecAfterFunction() {
    doTestGenerateDoc("<pre><b>Specification:</b><br/> foo() -&gt; ok<br/><br/></pre>",
                      """
                        -module(m).
                        -export([foo/0, f/0]).
                        foo() -> ok.
                        -spec foo() -> ok.
                        f() -> fo<caret>o().
                        """);
  }

  public void testFunctionDocIgnoresCommentOfPreviousFunctionAfterGroupedSpecs() {
    doTestGenerateDoc("<pre><b>Specification:</b><br/> foo(a, b) -&gt; ok<br/><br/></pre>",
                      """
                        -module(m).
                        -export([foo/1, foo/2, f/0]).
                        %% Does foo.
                        -spec foo(a) -> ok.
                        -spec foo(a, b) -> ok.
                        foo(A) -> foo(A, b).
                        foo(_A, _B) -> ok.
                        f() -> fo<caret>o(a, b).
                        """);
  }

  public void testFunctionDocShowsCommentAboveSpecAndCompileAttribute() {
    doTestGenerateDoc("<pre><b>Specification:</b><br/> foo() -&gt; ok<br/><br/><b>Comment:</b><br/> Does foo.</pre>",
                      """
                        -module(m).
                        -export([foo/0, f/0]).
                        %% Does foo.
                        -spec foo() -> ok.
                        -compile({inline, [foo/0]}).
                        -dialyzer({nowarn_function, foo/0}).
                        foo() -> ok.
                        f() -> fo<caret>o().
                        """);
  }

  public void testFunctionDocShowsCommentAboveDocAttribute() {
    doTestGenerateDoc("<pre><b>Specification:</b><br/> foo() -&gt; ok<br/><br/><b>Comment:</b><br/> Does foo.</pre>",
                      """
                        -module(m).
                        -export([foo/0, f/0]).
                        %% Does foo.
                        -doc "Foo.".
                        -spec foo() -> ok.
                        foo() -> ok.
                        f() -> fo<caret>o().
                        """);
  }

  public void testFunctionDocIgnoresTrailingCommentOfPreviousFunction() {
    doTestGenerateDoc("<pre></pre>",
                      """
                        -module(m).
                        -export([g/0, h/0, f/0]).
                        g() -> ok. %% trailing g
                        h() -> ok.
                        f() -> <caret>h().
                        """);
  }

  public void testFunctionDocIgnoresTrailingCommentOfPreviousAttribute() {
    doTestGenerateDoc("<pre></pre>",
                      """
                        -module(m).
                        -export([h/0, f/0]). %% trailing export
                        h() -> ok.
                        f() -> <caret>h().
                        """);
  }

  public void testFunctionDocDoesNotMergeTrailingCommentIntoOwnComment() {
    doTestGenerateDoc("<pre><b>Comment:</b><br/> Doc for h.</pre>",
                      """
                        -module(m).
                        -export([g/0, h/0, f/0]).
                        g() -> ok. %% trailing g
                        %% Doc for h.
                        h() -> ok.
                        f() -> <caret>h().
                        """);
  }

  public void testFunctionDocShowsCommentAboveSpecWithTrailingComment() {
    doTestGenerateDoc("<pre><b>Specification:</b><br/> foo() -&gt; ok<br/><br/><b>Comment:</b><br/> Does foo.</pre>",
                      """
                        -module(m).
                        -export([foo/0, f/0]).
                        %% Does foo.
                        -spec foo() -> ok. %% spec note
                        foo() -> ok.
                        f() -> fo<caret>o().
                        """);
  }

  public void testFunctionDocIgnoresCommentAboveUnrelatedSpecWithTrailingComment() {
    doTestGenerateDoc("<pre></pre>",
                      """
                        -module(m).
                        -export([g/0, h/0, f/0]).
                        %% Does g.
                        -spec g() -> ok. % note
                        h() -> ok.
                        g() -> ok.
                        f() -> <caret>h().
                        """);
  }

  public void testFunctionDocShowsCommentAboveMacroNamedSpec() {
    doTestGenerateDoc("<pre><b>Comment:</b><br/> Does h.</pre>",
                      """
                        -module(m).
                        -define(NAME, h).
                        -export([h/0, f/0]).
                        %% Does h.
                        -spec ?NAME() -> ok.
                        h() -> ok.
                        f() -> <caret>h().
                        """);
  }

  public void testFunctionDocIgnoresCommentAboveCompileAttributeForOtherFunction() {
    doTestGenerateDoc("<pre></pre>",
                      """
                        -module(m).
                        -export([g/0, h/0, f/0]).
                        %% Inline g for speed.
                        -compile({inline, [g/0]}). % note
                        h() -> ok.
                        g() -> ok.
                        f() -> <caret>h().
                        """);
  }

  public void testFunctionDocIgnoresCommentAboveDialyzerAttributeForOtherFunction() {
    doTestGenerateDoc("<pre></pre>",
                      """
                        -module(m).
                        -export([g/0, h/0, f/0]).
                        %% Suppress warning for g.
                        -dialyzer({nowarn_function, g/0}). % note
                        h() -> ok.
                        g() -> ok.
                        f() -> <caret>h().
                        """);
  }

  public void testFunctionDocShowsIndentedCommentOnFirstLine() {
    doTestGenerateDoc("<pre><b>Comment:</b><br/> First line doc.</pre>",
                      "  %% First line doc.\n" +
                      "foo() -> ok.\n" +
                      "f() -> fo<caret>o().\n");
  }

  public void testModuleDocIgnoresTrailingComment() {
    myFixture.configureByText("frame.erl", """
      -file("frame.erl", 1). %%% trailing
      -module(frame).
      """);
    PsiElement element = myFixture.configureByText("test.erl", """
      -module(test).
      demo() -> fra<caret>me:pack(<<>>).
      """).findReferenceAt(myFixture.getEditor().getCaretModel().getOffset()).resolve();
    assertInstanceOf(element, ErlangModule.class);
    assertNull(myErlangDocProvider.generateDoc(element, null));
  }

  public void testDocTextFromCustomHttpDocRoot() throws Exception {
    List<String> requestedPaths = Collections.synchronizedList(new ArrayList<>());
    HttpServer server = startDocServer(200, """
      <html>
        <h3>MODULE</h3>
      <p>Custom <a href="other.html">module</a>.</p>
        <h3>EXPORTS</h3>
      </html>
      """, requestedPaths);
    try {
      String docRootUrl = "http://127.0.0.1:" + server.getAddress().getPort() + "/otp";
      ErlangSdkModuleDocProvider provider = new ErlangSdkModuleDocProvider(getProject(), addCustomDocLibrary(docRootUrl));
      List<String> urls = provider.getExternalDocUrls();
      assertEquals(List.of(docRootUrl + "/lib/custom-1.0/doc/html/custom.html"), urls);
      assertSame(urls, provider.getExternalDocUrls());
      assertEquals("<html>\n" +
                   ErlangSdkDocProviderBase.HTTP_STYLE +
                   "<body>\n" +
                   "  <h3>MODULE</h3><p>Custom <a href=\"psi_element://other\">module</a>.</p>\n" +
                   "</body></html>\n",
                   provider.getDocText());
      assertEquals(List.of("/otp/lib/custom-1.0/doc/html/custom.html"), requestedPaths);
    }
    finally {
      server.stop(0);
      removeCustomDocLibrary();
    }
  }

  public void testDocTextFromCustomHttpDocRootWithoutEntry() throws Exception {
    List<String> requestedPaths = Collections.synchronizedList(new ArrayList<>());
    HttpServer server = startDocServer(200, "<html>\n<p>No module section.</p>\n</html>\n", requestedPaths);
    try {
      String docRootUrl = "http://127.0.0.1:" + server.getAddress().getPort() + "/otp";
      ErlangSdkModuleDocProvider provider = new ErlangSdkModuleDocProvider(getProject(), addCustomDocLibrary(docRootUrl));
      assertNull(provider.getDocText());
      assertEquals(List.of("/otp/lib/custom-1.0/doc/html/custom.html"), requestedPaths);
    }
    finally {
      server.stop(0);
      removeCustomDocLibrary();
    }
  }

  public void testDocTextFromCustomHttpDocRootThatFails() throws Exception {
    List<String> requestedPaths = Collections.synchronizedList(new ArrayList<>());
    HttpServer server = startDocServer(404, "Not found", requestedPaths);
    try {
      String docRootUrl = "http://127.0.0.1:" + server.getAddress().getPort() + "/otp";
      ErlangSdkModuleDocProvider provider = new ErlangSdkModuleDocProvider(getProject(), addCustomDocLibrary(docRootUrl));
      assertNull(provider.getDocText());
      assertContainsElements(requestedPaths, "/otp/lib/custom-1.0/doc/html/custom.html");
    }
    finally {
      server.stop(0);
      removeCustomDocLibrary();
    }
  }

  public void testNoDocTextWithoutDocRoots() {
    myFixture.configureByText("nodoc.erl", "-module(nodoc).\n");
    ErlangSdkModuleDocProvider provider = new ErlangSdkModuleDocProvider(getProject(), myFixture.getFile().getVirtualFile());
    assertEmpty(provider.getExternalDocUrls());
    assertNull(provider.getDocText());
  }

  public void testRetrieveDocWithoutEntry() throws Exception {
    assertNull(retrieveDoc("""
                             -module(test).
                             test() ->
                                 lis<caret>ts:foreach(foo, bar).
                             """,
                           "<html>\n<p>No module documentation.</p>\n</html>\n"));
  }

  public void testRetrieveModernDocUntilEndOfPage() throws Exception {
    assertEquals("<p>List processing functions.</p>\n",
                 retrieveDoc("""
                               -module(test).
                               test() ->
                                   lis<caret>ts:foreach(foo, bar).
                               """,
                             "  <section id=\"moduledoc\">\n<p>List processing functions.</p>\n"));
  }

  public void testRetrieveModernDocUntilNextDetail() throws Exception {
    assertEquals("<p>List processing functions.</p>\n",
                 retrieveDoc("""
                               -module(test).
                               test() ->
                                   lis<caret>ts:foreach(foo, bar).
                               """,
                             "  <section id=\"moduledoc\">\n" +
                             "<p>List processing functions.</p>\n" +
                             "<section class=\"detail\" id=\"foreach/2\">\n" +
                             "<p>Documentation for foreach/2.</p>\n"));
  }

  public void testRetrieveLegacyDocOfProviderWithoutModernDoc() throws Exception {
    assertEquals("<!-- begin --><p>Legacy documentation.</p>\n",
                 legacyOnlyDocProvider().retrieveDoc(new BufferedReader(new StringReader(
                   "<section id=\"moduledoc\">\n" +
                   "<p>Modern documentation.</p>\n" +
                   "</section>\n" +
                   "<!-- begin -->\n" +
                   "<p>Legacy documentation.</p>\n" +
                   "<!-- end -->\n" +
                   "<p>After the entry.</p>\n"))));
  }

  public void testRetrieveLegacyDocUntilEndOfPage() throws Exception {
    assertEquals("<!-- begin --><p>Legacy documentation.</p>\n",
                 legacyOnlyDocProvider().retrieveDoc(new BufferedReader(new StringReader(
                   "<!-- begin -->\n<p>Legacy documentation.</p>\n"))));
  }

  @NotNull
  private ErlangSdkDocProviderBase legacyOnlyDocProvider() {
    myFixture.configureByText("legacy.erl", "-module(legacy).\n");
    return new ErlangSdkDocProviderBase(getProject(), myFixture.getFile().getVirtualFile()) {
      @NotNull
      @Override
      protected String getInDocRef() {
        return "";
      }

      @Override
      protected boolean isDocEnd(@NotNull String line) {
        return line.equals("<!-- end -->");
      }

      @Override
      protected boolean isDocBegin(@NotNull String line) {
        return line.equals("<!-- begin -->");
      }
    };
  }

  @NotNull
  private static HttpServer startDocServer(int status, @NotNull String body, @NotNull List<String> requestedPaths)
    throws IOException {
    HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
    server.createContext("/", exchange -> {
      requestedPaths.add(exchange.getRequestURI().getPath());
      byte[] bytes = body.getBytes(StandardCharsets.UTF_8);
      exchange.getResponseHeaders().add("Content-Type", "text/html; charset=UTF-8");
      exchange.sendResponseHeaders(status, bytes.length);
      try (OutputStream out = exchange.getResponseBody()) {
        out.write(bytes);
      }
    });
    server.start();
    return server;
  }

  private static final String CUSTOM_DOC_LIBRARY = "customDocLib";

  /**
   * Adds a module library with the sources of the application {@code custom-1.0} and the given documentation root.
   */
  @NotNull
  private VirtualFile addCustomDocLibrary(@NotNull String docRootUrl) {
    VirtualFile libRoot = LocalFileSystem.getInstance().refreshAndFindFileByPath("testData/documentation/customDocLib/");
    assertNotNull(libRoot);
    ModuleRootModificationUtil.updateModel(getModule(), model -> {
      Library.ModifiableModel library = model.getModuleLibraryTable().createLibrary(CUSTOM_DOC_LIBRARY).getModifiableModel();
      library.addRoot(libRoot, OrderRootType.SOURCES);
      library.addRoot(docRootUrl, JavadocOrderRootType.getInstance());
      library.commit();
    });
    VirtualFile file = libRoot.findFileByRelativePath("custom-1.0/src/custom.erl");
    assertNotNull(file);
    return file;
  }

  private void removeCustomDocLibrary() {
    ModuleRootModificationUtil.updateModel(getModule(), model -> {
      for (OrderEntry entry : model.getOrderEntries()) {
        if (entry instanceof LibraryOrderEntry libraryEntry && CUSTOM_DOC_LIBRARY.equals(libraryEntry.getLibraryName())) {
          model.removeOrderEntry(entry);
        }
      }
    });
  }

  private void doTestGenerateDocOfDefinition(@NotNull String expected, @NotNull String text) {
    myFixture.configureByText("test.erl", text);
    PsiElement originalElement = myFixture.getFile().findElementAt(myFixture.getEditor().getCaretModel().getOffset());
    ErlangFunction function = PsiTreeUtil.getParentOfType(originalElement, ErlangFunction.class);
    assertNotNull(function);
    assertEquals(expected, myErlangDocProvider.generateDoc(function, originalElement));
  }

  private void doTestGenerateDoc(@NotNull String expected, @NotNull String text) {
    PsiElement element = resolveElementAtCaret(text);
    PsiElement originalElement = myFixture.getFile().findElementAt(myFixture.getEditor().getCaretModel().getOffset());
    assertEquals(expected, myErlangDocProvider.generateDoc(element, originalElement));
  }

  @NotNull
  @Override
  protected LightProjectDescriptor getProjectDescriptor() {
    return new DefaultLightProjectDescriptor() {
      @Override
      public Sdk getSdk() {
        return ApplicationManager.getApplication().runWriteAction((Computable<Sdk>) () -> {
          Sdk mockSdk = ErlangSdkType.createMockSdk("testData/mockSdk-R15B02/", ErlangSdkRelease.V_R15B02);
          // Set local SDK documentation path
          SdkModificator sdkModificator = mockSdk.getSdkModificator();
          VirtualFile localDocDir = LocalFileSystem.getInstance().findFileByPath("testData/mockSdk-R15B02/");
          sdkModificator.addRoot(localDocDir, JavadocOrderRootType.getInstance());
          // An OTP application whose module source lies in a subdirectory of src, as inets keeps httpc.erl in src/http_client
          VirtualFile nestedSdkLib = LocalFileSystem.getInstance().findFileByPath("testData/documentation/nestedSdkLib/");
          sdkModificator.addRoot(nestedSdkLib, OrderRootType.SOURCES);
          sdkModificator.addRoot(nestedSdkLib, OrderRootType.CLASSES);
          // An Erlang home, whose applications are in its lib folder
          VirtualFile sdkHome = LocalFileSystem.getInstance().findFileByPath("testData/documentation/sdkHome/");
          sdkModificator.addRoot(sdkHome, OrderRootType.SOURCES);
          sdkModificator.addRoot(sdkHome, OrderRootType.CLASSES);
          VirtualFile nestedSdkDoc = LocalFileSystem.getInstance().findFileByPath("testData/documentation/nestedSdkDoc/");
          sdkModificator.addRoot(nestedSdkDoc, JavadocOrderRootType.getInstance());
          sdkModificator.commitChanges();
          return mockSdk;
        });
      }
    };
  }

  // #1396: the documentation hover builds the presentation of the target that the reference resolves to
  public void testPresentationOfBifInFunWithArity() {
    doTestTargetPresentation("""
                               -module(test).
                               -export([f/0]).
                               f() -> fun ab<caret>s/1.
                               """);
  }

  public void testPresentationOfModuleInfoInRemoteFunWithArity() {
    doTestTargetPresentation("""
                               -module(test).
                               -export([g/0]).
                               g() -> fun lists:module_<caret>info/0.
                               """);
  }

  public void testPresentationOfModuleInfoInExport() {
    doTestTargetDescriptions("module_info/0", """
                               -module(test).
                               -export([module_<caret>info/0]).
                               """);
  }

  public void testPresentationOfBifInSpec() {
    doTestTargetDescriptions("abs", """
                               -module(test).
                               -spec ab<caret>s(integer()) -> integer().
                               """);
  }

  public void testDescriptionsOfBifInFunWithArity() {
    doTestTargetDescriptions("abs/1", """
                               -module(test).
                               -export([f/0]).
                               f() -> fun ab<caret>s/1.
                               """);
  }

  // #1467: the title of a self-resolving reference is its name and arity, not the raw source text of the owner
  public void testDescriptionsOfBifInFunWithArityOverTwoLines() {
    doTestTargetDescriptions("abs/1", """
                               -module(test).
                               -export([f/0]).
                               f() -> fun ab<caret>s  /
                                 1.
                               """);
  }

  public void testDescriptionsOfBifCallOverTwoLines() {
    doTestTargetDescriptions("abs/1", """
                               -module(test).
                               -export([f/0]).
                               f() -> ab<caret>s(
                                 1).
                               """);
  }

  public void testDescriptionsOfBifCall() {
    doTestTargetDescriptions("abs/1", """
                               -module(test).
                               -export([f/0]).
                               f() -> ab<caret>s(-1).
                               """);
  }

  public void testDescriptionsOfModuleInfoInRemoteFunWithArity() {
    doTestTargetDescriptions("module_info/0", """
                               -module(test).
                               -export([g/0]).
                               g() -> fun lists:module_<caret>info/0.
                               """);
  }

  public void testDescriptionsOfModuleInfoInExportOverTwoLines() {
    doTestTargetDescriptions("module_info/0", """
                               -module(test).
                               -export([module_<caret>info /
                                         0]).
                               """);
  }

  public void testDescriptionsOfQuotedOperatorInRemoteFunWithArity() {
    doTestTargetDescriptions("'+'/2", """
                               -module(test).
                               -export([f/0]).
                               f() -> fun erlang:'<caret>+'/2.
                               """);
  }

  public void testDescriptionsOfQuotedOperatorInRemoteCall() {
    doTestTargetDescriptions("'+'/2", """
                               -module(test).
                               -export([f/0]).
                               f() -> erlang:'<caret>+'(1, 2).
                               """);
  }

  public void testDescriptionsOfWordOperatorInRemoteFunWithArity() {
    doTestTargetDescriptions("'not'/1", """
                               -module(test).
                               -export([f/0]).
                               f() -> fun erlang:'n<caret>ot'/1.
                               """);
  }

  public void testDescriptionsOfWordOperatorInRemoteCall() {
    doTestTargetDescriptions("'div'/2", """
                               -module(test).
                               -export([f/0]).
                               f() -> erlang:'d<caret>iv'(4, 2).
                               """);
  }

  public void testDescriptionsOfNeedlesslyQuotedBifCall() {
    doTestTargetDescriptions("abs/1", """
                               -module(test).
                               -export([f/0]).
                               f() -> 'ab<caret>s'(1).
                               """);
  }

  private void doTestTargetDescriptions(@NotNull String expectedName, @NotNull String text) {
    PsiElement element = resolveElementAtCaret(text);
    assertInstanceOf(element, NavigationItem.class);
    ItemPresentation presentation = ((NavigationItem) element).getPresentation();
    assertNotNull(presentation);
    assertEquals(expectedName, presentation.getPresentableText());
    assertEquals("function", ElementDescriptionUtil.getElementDescription(element, UsageViewTypeLocation.INSTANCE));
  }

  private void doTestTargetPresentation(@NotNull String text) {
    PsiElement element = resolveElementAtCaret(text);
    assertInstanceOf(element, NavigationItem.class);
    ItemPresentation presentation = ((NavigationItem) element).getPresentation();
    assertNotNull(presentation);
    assertFalse("<unknown>".equals(presentation.getPresentableText()));
  }

  private void doTestGetUrls(@NotNull String expected, @NotNull String text) {
    PsiElement element = resolveElementAtCaret(text);
    assertEquals(expected, myErlangDocProvider.getUrlFor(element, null).getFirst());
  }

  private void doTestQuickNavigateInfo(@NotNull String expected, @NotNull String text) {
    PsiElement element = resolveElementAtCaret(text);
    assertEquals(expected, myErlangDocProvider.getQuickNavigateInfo(element, null));
  }

  private void doTestExternalDoc(@NotNull String expected, @NotNull String text) {
    PsiElement element = resolveElementAtCaret(text);
    List<String> urls = myErlangDocProvider.getUrlFor(element, null);
    assertEquals(expected, myErlangDocProvider.fetchExternalDocumentation(getProject(), element, urls, false));
  }

  @Nullable
  private String retrieveDoc(@NotNull String text, @NotNull String html) throws IOException {
    PsiElement element = resolveElementAtCaret(text);
    ElementDocProvider elementDocProvider = ElementDocProviderFactory.create(element);
    assertInstanceOf(elementDocProvider, ErlangSdkDocProviderBase.class);
    return ((ErlangSdkDocProviderBase)elementDocProvider).retrieveDoc(new BufferedReader(new StringReader(html)));
  }

  /**
   * Mimics the markup of an entry on a modern (ex_doc based) erlang.org documentation page.
   */
  @NotNull
  private static String modernFunctionSection(@NotNull String id,
                                              @NotNull String signature,
                                              @NotNull String notes,
                                              @NotNull String docstring) {
    String name = signature.substring(0, signature.indexOf('('));
    return "<section class=\"detail\" id=\"" + id + "\">\n" +
           "\n" +
           "  <div class=\"detail-header\">\n" +
           "    <a href=\"#" + id + "\" class=\"detail-link\" data-no-tooltip=\"\" aria-label=\"Link to this function\">\n" +
           "      <i class=\"ri-link-m\" aria-hidden=\"true\"></i>\n" +
           "    </a>\n" +
           "    <div class=\"heading-with-actions\">\n" +
           "      <h1 class=\"signature\" translate=\"no\">" + signature + "</h1>\n" +
           "\n" +
           notes +
           "\n" +
           "        <a href=\"https://github.com/erlang/otp/blob/OTP-29.1.2/lib/stdlib/src/io.erl#L1332\" class=\"icon-action\" rel=\"help nofollow\" aria-label=\"View Source\">\n" +
           "          <i class=\"ri-code-s-slash-line\" aria-hidden=\"true\"></i>\n" +
           "        </a>\n" +
           "\n" +
           "    </div>\n" +
           "  </div>\n" +
           "\n" +
           "  <section class=\"docstring\">\n" +
           "\n" +
           (id.startsWith("t:") ? "" :
           "      <div class=\"specs\">\n" +
           "\n" +
           "          <pre translate=\"no\">-spec " + name + "() -&gt; term().</pre>\n" +
           "\n" +
           "      </div>\n" +
           "\n") +
           docstring + "\n" +
           "  </section>\n" +
           "</section>\n";
  }

  @NotNull
  private PsiElement resolveElementAtCaret(@NotNull String text) {
    myFixture.configureByText("test.erl", text);
    int caretPosition = myFixture.getEditor().getCaretModel().getOffset();
    PsiReference psiReference = myFixture.getFile().findReferenceAt(caretPosition);
    PsiElement resolve = ErlangMacroResolve.firstTarget(psiReference);
    assertNotNull(resolve);
    return resolve;
  }
}
