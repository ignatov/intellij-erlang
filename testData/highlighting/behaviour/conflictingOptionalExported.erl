-<warning descr="Conflicting behaviours - callback extra/1 required by 'bOpt1', 'bOpt2'">module(conflictingOptionalExported)</warning>.
-behaviour(bOpt1).
-behaviour(bOpt2).
-export([req1/0, req2/0, extra/1]).

req1() -> ok.
req2() -> ok.
extra(_) -> ok.
