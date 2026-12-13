-module(captured).
-export([f/0]).

-define(M(Expr), (fun() -> A = 1, Expr end)()).

f() -> ?M(A + 1).
