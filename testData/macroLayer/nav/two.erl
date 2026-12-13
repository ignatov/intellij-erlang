-module(two).
-export([two/0, go/0]).

-define(TWO(N), N() -> N(1)).

?TWO(two).
two(_) -> ok.

go() -> two().
