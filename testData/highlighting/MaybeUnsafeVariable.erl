-module('MaybeUnsafeVariable').
-export([match_after/1, else_pattern/1, outer_bound_ok/1, fun_shadow_ok/1, lc_shadow_ok/1, sibling_else_ok/1, match_rhs/1]).
id(A) -> A.

match_after(A) ->
    id(maybe <warning descr="Unused variable 'X'">X</warning> ?= A, ok end),
    <error descr="Variable 'X' is unsafe in 'maybe'">X</error> = 1,
    X.

else_pattern(A) ->
    maybe
        <warning descr="Unused variable 'X'">X</warning> ?= A,
        ok
    else
        <error descr="Variable 'X' is unsafe in 'maybe'">X</error> -> X
    end.

outer_bound_ok(A) ->
    X = 1,
    id(case maybe X ?= A end of X -> ok end),
    X.

fun_shadow_ok(A) ->
    maybe <warning descr="Unused variable 'X'">X</warning> ?= A, ok end,
    fun(X) -> X end.

lc_shadow_ok(A) ->
    maybe <warning descr="Unused variable 'X'">X</warning> ?= A, ok end,
    [X || X <- [1]].

sibling_else_ok(A) ->
    maybe
        ok ?= A
    else
        {a, X} -> X;
        {b, X} -> X
    end.

match_rhs(A) ->
    <error descr="Variable 'X' is unsafe in 'maybe'">X</error> = maybe X ?= A, X end,
    X.
