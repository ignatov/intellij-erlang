-module(conflict).
-export([f/0, g/1]).

-define(M(Expr), (fun() -> A = 1, Expr end)()).

f() -> ?M(A + 1).
g(SweepRenamed) -> ?M(SweepRenamed).
