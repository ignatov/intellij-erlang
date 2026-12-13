-module(splitForm).
-behaviour(splitFormBehaviour).
-export([start/0, setup/0, terminate/2]).

-define(PAR, ()).

start() ->
  setup?PAR,
  terminate(a, b).

setup() -> ok.

terminate(_, _) -> ok.
