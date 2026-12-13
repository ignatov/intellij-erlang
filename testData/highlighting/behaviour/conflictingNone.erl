-module(conflictingNone).
-behaviour(b1).
-behaviour(b2).

-export([init0/0, init1/1, init3/1, init4/1]).

init0() -> ok.
init1(_) -> ok.
init3(_) -> ok.
init4(_) -> ok.
