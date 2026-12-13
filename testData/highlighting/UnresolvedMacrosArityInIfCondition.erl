-module('UnresolvedMacrosArityInIfCondition').
-export([f/0]).
-define(X(A), A).
-if(<error descr="Argument mismatch for macro '?X': no definition takes 0 arguments">?X</error>()).
-endif.
f() -> ok.
