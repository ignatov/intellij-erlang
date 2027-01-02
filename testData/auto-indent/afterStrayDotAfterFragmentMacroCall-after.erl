-module(greet).
-export([start/0, setup/0]).

-define(PAR, ()).

setup() -> ok.

start() ->
  setup?PAR,
  X = foo(1).
Y = 2,
<caret>
