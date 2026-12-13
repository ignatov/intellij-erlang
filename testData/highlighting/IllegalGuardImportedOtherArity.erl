-import(mymod, [abs/2]).
-export([f/1]).

f(X) when abs(X) > 0 -> ok.
