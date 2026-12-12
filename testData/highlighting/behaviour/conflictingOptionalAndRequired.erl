-module(conflictingOptionalAndRequired).
-behaviour(bOpt1).
-behaviour(bReqExtra).
-export([req1/0]).

req1() -> ok.
