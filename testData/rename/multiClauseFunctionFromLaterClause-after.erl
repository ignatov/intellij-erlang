-module(multiClauseFunctionFromLaterClause).
-export([bar/1]).

bar(0) -> ok;
bar(N) -> bar(N - 1).
