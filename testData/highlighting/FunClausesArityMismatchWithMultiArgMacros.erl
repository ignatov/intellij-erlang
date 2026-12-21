-export([f/0, g/0, h/0]).
-define(ARGS, X, Y).
-define(PAIR(A, B), A, B).
f() ->
    fun(A, B) -> {A, B}; (?ARGS) -> ok end.
g() ->
    fun(A, B) -> {A, B}; (?PAIR(X, Y)) -> {X, Y} end.
h() ->
    fun(?PAIR(X, Y)) -> {X, Y}; (A, B) -> {A, B} end.
