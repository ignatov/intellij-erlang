-module('IllegalGuardUndecidedInInclude2').
-export([f/1, g/1, j/1]).
-include("IllegalGuardUndecidedInInclude2.hrl").

f(X) when abs(X) > 0 -> ok.
g(X) when is_list(X) -> ok.
j(<<A:(abs(1))>>) -> A.
