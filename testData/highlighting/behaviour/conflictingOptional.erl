-module(conflictingOptional).
-behaviour(bOpt1).
-behaviour(bOpt2).
-export([req1/0, req2/0]).

req1() -> ok.
req2() -> ok.
