-export([f/0, g/0, h/0, i/0]).
-define(EMPTY, ).
-ifdef(COND_FLAG).
-define(COND, X).
-else.
-define(COND, X, Y).
-endif.
f() ->
    fun(?EMPTY) -> 1; () -> 2 end.
g() ->
    fun(?UNKNOWN) -> 1; (A, B) -> {A, B} end.
h() ->
    fun(?COND) -> 1; (A, B) -> {A, B} end.
i() ->
    fun(?LINE) -> 1; (A, B) -> {A, B} end.
