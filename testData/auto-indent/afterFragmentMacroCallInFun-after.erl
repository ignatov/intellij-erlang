-module(greet).
-export([start/0, setup/0]).

-define(PAR, ()).

start() ->
  F = fun() ->
        setup?PAR,
        <caret>
        ok
  end,
  F().

setup() -> ok.
