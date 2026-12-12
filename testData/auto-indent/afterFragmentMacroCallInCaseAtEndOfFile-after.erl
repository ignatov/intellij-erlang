-module(greet).
-export([start/1, setup/0]).

-define(PAR, ()).

setup() -> ok.

start(X) ->
  case X of
    a ->
      setup?PAR,
      <caret>