-<warning descr="Conflicting behaviours - callback init1/1 required by 'b1', 'b3'">module(conflictingUnresolved)</warning>.
-behaviour(b1).
-behaviour(missing).
-behaviour(b3).

-export([init0/0, init1/1, init3/1]).

init0() -> ok.
init1(_) -> ok.
init3(_) -> ok.
