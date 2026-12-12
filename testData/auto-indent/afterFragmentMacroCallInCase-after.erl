-module(greet).
-export([start/1, setup/0]).

-define(PAR, ()).

start(X) ->
  case X of
    a ->
      setup?PAR,
      <caret>
      ok;
    _ ->
      ok
  end.

setup() -> ok.
