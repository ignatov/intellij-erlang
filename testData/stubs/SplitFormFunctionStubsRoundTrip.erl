-module('SplitFormFunctionStubsRoundTrip').
-export([start/0, setup/0, hello/0]).

-define(PAR, ()).
-define(DEF(Name), Name() -> ok).

start() ->
  setup?PAR,
  hello(),
  ok.

setup() -> ok.

?DEF(hello).
