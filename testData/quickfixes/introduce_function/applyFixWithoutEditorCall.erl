-module(foo).

-export([foo/0]).

foo() ->
  lll(1, aaaa, ooo, {}, [], init2(111)).

init2(N) -> N.
