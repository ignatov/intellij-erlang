-export([f/2]).
f(A, Rest) -> io:format("~p ~p ~p~n", [A | Rest]).
