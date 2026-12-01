-module(snapshot_size_target).
-export([go/1]).

go(N) -> sum(lists:seq(1, N)).
sum([]) -> 0;
sum([H | T]) -> H + sum(T).
