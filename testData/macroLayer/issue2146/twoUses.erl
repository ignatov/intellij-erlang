-module(twoUses).
-export([f/0, g/1]).

-define(M(Expr), (fun() -> A = 1, {A, Expr} end)()).

f() -> ?M(A + 1).
g(B) -> ?M(A + B).
