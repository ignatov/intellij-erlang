-export([f/0, g/0]).
-define(SPLIT, a}, {b).
-define(PAT_SPLIT, {?SPLIT}).
f() ->
    fun({?SPLIT}) -> ok; (A, B) -> {A, B} end.
g() ->
    fun(?PAT_SPLIT) -> ok; (A, B) -> {A, B} end.
