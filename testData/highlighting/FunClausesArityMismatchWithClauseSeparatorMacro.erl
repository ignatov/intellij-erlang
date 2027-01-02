-export([f/0]).
-define(PAT, a; b).
f() ->
    fun(<error descr="The expansion of ?PAT is not valid Erlang: syntax error before: ';'">?PAT</error>) -> ok; (A, B) -> {A, B} end.
