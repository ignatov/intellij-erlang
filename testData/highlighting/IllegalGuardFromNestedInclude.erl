-module('IllegalGuardFromNestedInclude').
-export([f/1, g/1, h/1, i/1, j/1]).
-include("IllegalGuardFromNestedInclude.hrl").

f(X) when <error descr="Call to local/imported function helper/1 is illegal in guard">helper(X)</error> -> ok.
g(X) when is_list(X) -> ok.
h(X) when <error descr="Call to local/imported function member/2 is illegal in guard">member(X, [1])</error> -> ok.
i(X) when <error descr="Call to local/imported function abs/1 is illegal in guard">abs(X)</error> > 0 -> ok.
j(<<A:(<error descr="Illegal pattern">abs(1)</error>)>>) -> A.
