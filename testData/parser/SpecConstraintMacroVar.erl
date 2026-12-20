-module(t).
-export([f/1, g/1, h/2]).
-define(V, X).
-define(MV(A), A).

-spec f(X) -> X when ?V :: atom().
f(X) -> X.

-spec g(X) -> X when ?MV(X) :: atom().
g(X) -> X.

-spec h(?V :: atom(), integer()) -> ok.
h(_, _) -> ok.
