-module(greet).
-export([start/1, setup/0]).

-define(PAR, ()).

start(_) ->
  F = fun() ->
        setup?PAR,
        <caret>
  end,
  F().

setup() -> ok.
