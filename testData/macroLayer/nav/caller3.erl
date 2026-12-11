-module(caller3).
-export([go/0]).

go() -> greet3:hello().
