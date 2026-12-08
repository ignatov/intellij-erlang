-module(multiClauseFunctionFromLaterClause).
-export([foo/1]).

foo(0) -> ok;
fo<caret>o(N) -> foo(N - 1).
