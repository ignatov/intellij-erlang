-<warning descr="Conflicting behaviours - callback init1/1 required by 'b1', 'b3', 'b4'">module(conflictingThreeOwners)</warning>.
-behaviour(b1).
-behaviour(b3).
-behaviour(b4).

-export([init0/0, init1/1, init3/1]).

init0() -> ok.
init1(_) -> ok.
init3(_) -> ok.
