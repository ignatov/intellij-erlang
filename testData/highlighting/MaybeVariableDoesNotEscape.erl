-module('MaybeVariableDoesNotEscape').
-export([f/1, g/1, h/1, id/1]).
f(A) ->
    id(maybe <warning descr="Unused variable 'X'">X</warning> ?= A, ok end),
    <error descr="Variable 'X' is unbound">X</error>.
g(A) ->
    id(case maybe <warning descr="Unused variable 'X'">X</warning> ?= A end of _ -> <error descr="Variable 'X' is unbound">X</error> end).
h(A) ->
    id(case maybe <warning descr="Unused variable 'X'">X</warning> ?= A end of <error descr="Variable 'X' is unsafe in 'maybe'">X</error> -> ok end).
id(A) -> A.
