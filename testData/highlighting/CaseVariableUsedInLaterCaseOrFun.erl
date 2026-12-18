-export([f/1, g/1]).

f(A) -> case A of X -> ok end, case A of _ -> foo(X) end.

g(A) -> case A of X -> ok end, fun() -> X end.

foo(X) -> X.
