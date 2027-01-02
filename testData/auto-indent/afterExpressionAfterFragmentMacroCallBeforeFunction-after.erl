-module(greet).
-export([start/0, setup/0]).

-define(PAR, ()).

setup() -> ok.

start() ->
  setup?PAR,
  X = 1,
  <caret>

other() -> ok.
