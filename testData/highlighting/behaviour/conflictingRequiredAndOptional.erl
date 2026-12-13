-<warning descr="Conflicting behaviours - callback req1/0 required by 'bOpt1', 'bOpt3'">module(conflictingRequiredAndOptional)</warning>.
-behaviour(bOpt1).
-behaviour(bOpt3).
-export([req1/0]).

req1() -> ok.
