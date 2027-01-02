-export([f/0]).
-define(P, a).
-if(true).
-undef(P).
-define(P, a, b).
-endif.
f() ->
    fun(?P) -> ok; (A, B) -> {A, B} end.
