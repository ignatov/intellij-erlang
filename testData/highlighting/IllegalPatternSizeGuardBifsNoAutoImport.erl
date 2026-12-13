-compile({no_auto_import, [max/2, min/2]}).
-import(erlang, [min/2]).
-export([h/2, m/2, k/2]).

h(L, B) -> <<X:(<error descr="Illegal pattern">max(L, 1)</error>)>> = B, X.
m(L, M) -> #{<error descr="Illegal pattern">max(L, 1)</error> := V} = M, V.
k(L, B) -> <<X:(min(L, 1))>> = B, X.
