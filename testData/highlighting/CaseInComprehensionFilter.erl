-module('CaseInComprehensionFilter').
-export([f/1]).
f(L) ->
    [R || X <- L, case X of 1 -> R = a; _ -> R = b end =/= c, R =/= d].
