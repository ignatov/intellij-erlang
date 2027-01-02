-export([f/0]).
-define(PAT, {a, b}).
f() ->
    fun(?PAT) -> ok; <error descr="Head mismatch: should have arity 1">(A, B)</error> -> {A, B} end.
