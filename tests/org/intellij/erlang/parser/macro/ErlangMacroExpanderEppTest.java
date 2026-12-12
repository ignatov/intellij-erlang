package org.intellij.erlang.parser.macro;

import com.intellij.openapi.util.TextRange;
import com.intellij.psi.TokenType;
import com.intellij.psi.tree.IElementType;
import org.intellij.erlang.ErlangParserDefinition;
import org.intellij.erlang.parser.ErlangLexer;
import org.intellij.erlang.parser.macro.ErlangMacroExpander.Expansion;
import org.intellij.erlang.parser.macro.ErlangMacroExpander.Form;
import org.intellij.erlang.utils.ErlangLightPlatformCodeInsightFixtureTestCase;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * The expanded text of a form is what epp gives (OTP 29.1, {@code erlc -P}; the probes are named per test). A form
 * that epp rejects is not substituted.
 */
public class ErlangMacroExpanderEppTest extends ErlangLightPlatformCodeInsightFixtureTestCase {
  private Expansion expand(String text) {
    return ErlangMacroExpander.expand(text, new ErlangLexer(getProject()), 4000);
  }

  /** Expands with headers: name, text, name, text, ... (an include string is a header name). */
  private Expansion expand(String text, String... headers) {
    Map<String, ErlangMacroExpander.HeaderSummary> map = new HashMap<>();
    for (int i = 0; i < headers.length; i += 2) {
      map.put(headers[i], ErlangMacroExpander.summarize(headers[i + 1], new ErlangLexer(getProject()), headers[i]));
    }
    return ErlangMacroExpander.expand(text, new ErlangLexer(getProject()), 4000, (owner, attribute, string) -> map.get(string));
  }

  /** The tokens of the expanded form that starts with the prefix, joined by single spaces. */
  private String form(Expansion x, String prefix) {
    int at = x.sourceText.toString().indexOf(prefix);
    assertTrue(prefix, at >= 0);
    Form f = x.formAtSource(at);
    assertNotNull(f);
    return tokens(x.text.substring(f.expStart, f.expEnd));
  }

  private String tokens(String text) {
    ErlangLexer lexer = new ErlangLexer(getProject());
    lexer.start(text);
    List<String> r = new ArrayList<>();
    for (IElementType t; (t = lexer.getTokenType()) != null; lexer.advance()) {
      if (t == TokenType.WHITE_SPACE || ErlangParserDefinition.COMMENTS.contains(t)) continue;
      r.add(lexer.getTokenText());
    }
    return String.join(" ", r);
  }

  private String form(String text, String prefix) {
    return form(expand(text), prefix);
  }

  /** B5 (probe p4): the argument ?PAIR is not expanded before the substitution; ?G gets one argument. epp: one. */
  public void testArgumentIsSubstitutedRaw() {
    assertEquals("a ( ) -> one .", form("""
                                          -module(p4).
                                          -define(PAIR, x, y).
                                          -define(G(X), one).
                                          -define(G(X, Y), two).
                                          -define(CALL(A), ?G(A)).
                                          a() -> ?CALL(?PAIR).
                                          """, "a()"));
  }

  /** B5 (probe p7): ?F(?F) is no circular macro for epp: 1(1), ok, ok. */
  public void testMacroAsItsOwnArgumentIsNotCircular() {
    Expansion x = expand("-module(p7).\n-define(F(X), X(1), ok).\nb(_) -> ?F(?F).\n");
    assertEquals("b ( _ ) -> 1 ( 1 ) , ok , ok .", form(x, "b(_)"));
    assertNull(x.formAtSource(x.sourceText.toString().indexOf("b(_)")).circularMacro);
  }

  /** B5 (probe argpre): ?G(?F) gives ?F(1), so F/1: [1]. The plugin made "; (1)" of F/0. */
  public void testArgumentMacroTakesArgumentsFromTheBody() {
    assertEquals("f ( ) -> [ 1 ] .", form("-module(argpre).\n-define(F, ;).\n-define(F(X), [X]).\n-define(G(X), X(1)).\nf() -> ?G(?F).\n", "f()"));
    assertEquals("f ( ) -> [ 1 ] .", form("-module(argpre2).\n-define(F, x).\n-define(F(X), [X]).\n-define(G(X), X(1)).\nf() -> ?G(?F).\n", "f()"));
  }

  /** B5 (probe circ_arity): F/1 uses F/0, which uses nothing: no cycle. epp: {1, 2}. */
  public void testUseOfAnotherArityIsNoCycle() {
    assertEquals("f ( ) -> { 1 , 2 } .", form("-module(circ_arity).\n-define(F(X), {?F, X}).\n-define(F, 1).\nf() -> ?F(2).\n", "f()"));
  }

  /** B5: a body that uses itself is circular for epp ("circular macro 'F'"), also through another macro. */
  public void testCircularBodies() {
    Expansion x = expand("-module(c).\n-define(F(X), [?F(X)]).\n-define(A, ?B).\n-define(B, {?A}).\nf() -> ?F(1).\ng() -> ?A.\n");
    assertEquals("F", x.formAtSource(x.sourceText.toString().indexOf("f()")).circularMacro);
    assertEquals("A", x.formAtSource(x.sourceText.toString().indexOf("g()")).circularMacro);
  }

  /** B5 (probe p2): ??Y of a name that is not a parameter is the variable Y. epp: [Y, 1]. */
  public void testStringifyOfANonParameter() {
    assertEquals("j ( Y ) -> [ Y , 1 ] .", form("-module(p2).\n-define(T(X), [??Y, X]).\nj(Y) -> ?T(1).\n", "j(Y)"));
  }

  private static final String[] PREDEFINED = {"MODULE", "MODULE_STRING", "FILE", "LINE", "MACHINE", "BEAM", "OTP_RELEASE",
    "FEATURE_AVAILABLE", "FEATURE_ENABLED", "FUNCTION_NAME", "FUNCTION_ARITY", "BASE_MODULE", "BASE_MODULE_STRING"};

  /**
   * B6 (probes p3, b6): which predefined macros -ifdef sees, before and after -module. epp: MODULE and MODULE_STRING
   * only after -module; FUNCTION_NAME, FUNCTION_ARITY, BASE_MODULE, BASE_MODULE_STRING never (no -extends).
   */
  public void testIfdefOfPredefinedMacros() {
    StringBuilder text = new StringBuilder();
    for (int i = 0; i < PREDEFINED.length; i++) {
      text.append("-ifdef(").append(PREDEFINED[i]).append("). -define(B").append(i).append(", yes). -else. -define(B").append(i).append(", no). -endif.\n");
    }
    text.append("-module(b6).\n");
    for (int i = 0; i < PREDEFINED.length; i++) {
      text.append("-ifdef(").append(PREDEFINED[i]).append("). -define(A").append(i).append(", yes). -else. -define(A").append(i).append(", no). -endif.\n");
    }
    List<String> uses = new ArrayList<>();
    for (int i = 0; i < PREDEFINED.length; i++) uses.add("{'" + PREDEFINED[i] + "', ?B" + i + ", ?A" + i + "}");
    text.append("f() -> [").append(String.join(", ", uses)).append("].\n");
    String expected = "f ( ) -> [ { ' MODULE ' , no , yes } , { ' MODULE_STRING ' , no , yes } , { ' FILE ' , yes , yes } , " +
                      "{ ' LINE ' , yes , yes } , { ' MACHINE ' , yes , yes } , { ' BEAM ' , yes , yes } , " +
                      "{ ' OTP_RELEASE ' , yes , yes } , { ' FEATURE_AVAILABLE ' , yes , yes } , " +
                      "{ ' FEATURE_ENABLED ' , yes , yes } , { ' FUNCTION_NAME ' , no , no } , " +
                      "{ ' FUNCTION_ARITY ' , no , no } , { ' BASE_MODULE ' , no , no } , { ' BASE_MODULE_STRING ' , no , no } ] .";
    assertEquals(expected, form(text.toString(), "f()"));
  }

  /** B6: -ifndef of BASE_MODULE is taken. */
  public void testIfndefOfBaseModule() {
    assertEquals("a ( ) -> yes .", form("-module(p3).\n-ifndef(BASE_MODULE). -define(A, yes). -else. -define(A, no). -endif.\na() -> ?A.\n", "a()"));
  }

  /** B7 (probe p8, b7): a default after the definition: the -ifndef branch is not taken. epp: 5000. */
  public void testDefaultAfterTheDefinition() {
    assertEquals("t ( ) -> 5000 .", form("-module(b7).\n-define(TIMEOUT, 5000).\n-ifndef(TIMEOUT).\n-define(TIMEOUT, 1000).\n-endif.\nt() -> ?TIMEOUT.\n", "t()"));
  }

  /** B7 (probe b7b): the -ifndef(T) branch is not taken, ?T has no definition of its arity: epp "argument mismatch". */
  public void testDefaultOfAnotherArityIsNotTaken() {
    Expansion x = expand("-module(b7b).\n-define(T(X), X).\n-ifndef(T).\n-define(T, 1).\n-endif.\nt() -> ?T.\n");
    assertEquals("t ( ) -> ? T .", form(x, "t()"));
    assertNull(x.outcomes.get(ErlangMacroExpander.Outcome.SUBSTITUTED));
  }

  /** B7 (probe b7c): the -else of a known -ifndef, and a known -ifdef before -elif and -else. epp: {some, yes}. */
  public void testElseOfAKnownCondition() {
    assertEquals("t ( ) -> { some , yes } .", form("""
                                                     -module(b7c).
                                                     -define(LEVEL, 1).
                                                     -ifndef(LEVEL).
                                                     -define(LOG, none).
                                                     -else.
                                                     -define(LOG, some).
                                                     -endif.
                                                     -ifdef(LEVEL).
                                                     -define(L2, yes).
                                                     -elif(true).
                                                     -define(L2, maybe).
                                                     -else.
                                                     -define(L2, no).
                                                     -endif.
                                                     t() -> {?LOG, ?L2}.
                                                     """, "t()"));
  }

  /** B7: an included header whose default comes after the file's own definition. epp: 5000. */
  public void testHeaderDefaultAfterTheDefinition() {
    Expansion x = expand("-module(m).\n-define(TIMEOUT, 5000).\n-include(\"d.hrl\").\nt() -> ?TIMEOUT.\n",
                         "d.hrl", "-ifndef(TIMEOUT).\n-define(TIMEOUT, 1000).\n-endif.\n");
    assertEquals("t ( ) -> 5000 .", form(x, "t()"));
  }

  /** B8 (probe b8): -undef inside a guarded header. epp: mine(a). */
  public void testUndefInsideAGuardedHeader() {
    Expansion x = expand("-module(b8).\n-include(\"a.hrl\").\n-include(\"b.hrl\").\nt() -> ?LOG(a).\n",
                         "a.hrl", "-define(LOG(X), theirs(X)).\n",
                         "b.hrl", "-ifndef(B_HRL).\n-define(B_HRL, 1).\n-undef(LOG).\n-define(LOG(X), mine(X)).\n-endif.\n");
    assertEquals("t ( ) -> mine ( a ) .", form(x, "t()"));
  }

  /** B8: -undef inside an unknown branch still does nothing (the branch may not be taken). */
  public void testUndefInsideAnUnknownBranch() {
    Expansion x = expand("-module(m).\n-define(LOG, a).\n-ifdef(DEBUG).\n-undef(LOG).\n-endif.\nt() -> ?LOG.\n");
    assertEquals("t ( ) -> a .", form(x, "t()"));
  }

  /** B12 (probe b12): a header's -define('X', ...) has the name X. */
  public void testQuotedNameInAHeader() {
    ErlangMacroExpander.HeaderSummary h = ErlangMacroExpander.summarize("-define('X', quoted).\n-undef('Y').\n", new ErlangLexer(getProject()), "q.hrl");
    assertEquals("X", h.directives.get(0).name());
    assertEquals("Y", h.directives.get(1).name());
    assertEquals("t ( ) -> quoted .", form(expand("-module(b12).\n-include(\"q.hrl\").\nt() -> ?'X'.\n", "q.hrl", "-define('X', quoted).\n"), "t()"));
  }

  /** A body that ends with ?G takes the arguments that follow its use in the body around it (probe k). epp: [2]. */
  public void testBodyEndingWithAUseTakesTheArgumentsAfterIt() {
    assertEquals("f ( ) -> [ 2 ] .", form("-module(k).\n-define(K(X), ?G).\n-define(G(Y), [Y]).\n-define(H(X), ?K(X)(2)).\nf() -> ?H(a).\n", "f()"));
  }

  /** #1917: the same at the top level: ?G at the end of K's body takes the (3) after ?K(a). epp (erlc -E): [3]. */
  public void testTopLevelBodyEndingWithAUseTakesTheArgumentsAfterIt() {
    assertEquals("g ( ) -> [ 3 ] .", form("-module(k).\n-define(K(X), ?G).\n-define(G(Y), [Y]).\ng() -> ?K(a)(3).\n", "g()"));
  }

  /** #1917: the use covers the arguments it took, which are expanded with it; a later use is its own. epp: [m], m. */
  public void testTopLevelUseCoversTheArgumentsItTakes() {
    String text = "-module(k).\n-define(K(X), ?G).\n-define(G(Y), [Y]).\n-define(M, m).\ng() -> ?K(a)(?M), ?M.\n";
    Expansion x = expand(text);
    assertEquals("g ( ) -> [ m ] , m .", form(x, "g()"));
    Form f = x.formAtSource(text.indexOf("g()"));
    assertTrue(f.complete);
    assertEquals(2, f.substitutedUses);
    int use = text.indexOf("?K");
    assertEquals(TextRange.create(use, text.indexOf(", ?M")),
                 x.useSourceRange(x.text.indexOf("[", f.expStart) + 1));
  }

  /** #1917: a body whose last macro takes no arguments leaves the list after the use in the text. epp: [x](3). */
  public void testTopLevelBodyEndingWithAUseWithoutParametersLeavesTheArguments() {
    assertEquals("g ( ) -> [ x ] ( 3 ) .", form("-module(k).\n-define(K(X), ?G).\n-define(G, [x]).\ng() -> ?K(a)(3).\n", "g()"));
  }

  /** ??X of an argument with quoted atoms (probe s). epp: "f ( 'A' , 'a b' , x )". */
  public void testStringifyOfQuotedAtoms() {
    assertEquals("f ( ) -> \"f ( 'A' , 'a b' , x )\" .", form("-module(s).\n-define(S(X), ??X).\nf() -> ?S(f('A', 'a b', x)).\n", "f()"));
  }

  /** #1921: epp writes an atom in its canonical form, so ??X of 'abc' is "abc" (erlc -P, OTP 27). */
  public void testStringifyDropsQuotesAtomDoesNotNeed() {
    assertEquals("f ( ) -> \"f ( abc , b )\" .", form("-module(s).\n-define(S(X), ??X).\nf() -> ?S(f('abc', 'b')).\n", "f()"));
  }

  /** #1921: reserved words and atoms that do not start with a lowercase letter keep their quotes; Latin-1 letters are name characters (erlc -P, OTP 27). */
  public void testStringifyKeepsQuotesAtomNeeds() {
    assertEquals("f ( ) -> \"f ( 'maybe' , 'else' , 'cond' , a@B_1 , \u00DFb , a\u00C0 , 'a\u00D7' , '_a' )\" .",
                 form("-module(s).\n-define(S(X), ??X).\nf() -> ?S(f('maybe', 'else', 'cond', 'a@B_1', '\u00DFb', 'a\u00C0', 'a\u00D7', '_a')).\n", "f()"));
  }

  /** #1918: ??X of a string with a real line break. epp (erlc -P): "\"a\\nb\"", a backslash and n, not a newline. */
  public void testStringifyOfStringWithLineBreak() {
    assertEquals("f ( ) -> \"\\\"a\\\\nb\\\"\" .", form("-module(s).\n-define(S(X), ??X).\nf() -> ?S(\"a\nb\").\n", "f()"));
  }

  /** #1918: ??X of strings with a real tab, \001 and DEL. epp (erlc -P): "\"a\\tb\"" and "\"a\\001\\db\"". */
  public void testStringifyOfStringWithControlCharacters() {
    assertEquals("f ( ) -> \"\\\"a\\\\tb\\\"\" .", form("-module(s).\n-define(S(X), ??X).\nf() -> ?S(\"a\tb\").\n", "f()"));
    assertEquals("f ( ) -> \"\\\"a\\\\001\\\\db\\\"\" .", form("-module(s).\n-define(S(X), ??X).\nf() -> ?S(\"a\u0001\u007Fb\").\n", "f()"));
  }

  /** -define(X foo) is badly formed for epp and defines nothing (probe d): ?X stays as it is. */
  public void testBadlyFormedDefineIsIgnored() {
    Expansion x = expand("-module(d).\n-define(X foo).\nf() -> ?X.\n");
    assertEquals("f ( ) -> ? X .", form(x, "f()"));
    assertEquals(Integer.valueOf(1), x.outcomes.get(ErlangMacroExpander.Outcome.NOT_IN_FILE));
    assertNull(x.outcomes.get(ErlangMacroExpander.Outcome.SUBSTITUTED));
  }
}
