-module(greet).
-export([start/0, setup/0]).

-define(PAR, ()).

start() ->
    setup?PAR,
    <caret>.

setup() -> ok.
