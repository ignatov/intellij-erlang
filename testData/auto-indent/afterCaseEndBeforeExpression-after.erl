-module(greet).
-export([start/1]).

start(X) ->
  case X of
    a ->
      ok
  end,
  <caret>
  ok.
