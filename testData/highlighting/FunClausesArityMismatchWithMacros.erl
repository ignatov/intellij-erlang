-export([f/0, g/0, h/0]).
-record(r, {a}).
-define(ONE, X).
-define(VAL, 1).
f() ->
    fun(?ONE) -> 1; <error descr="Head mismatch: should have arity 1">(A, B)</error> -> {A, B} end.
g() ->
    fun(#r{a = ?VAL}, Y) -> Y; <error descr="Head mismatch: should have arity 2">(A)</error> -> A end.
h() ->
    fun({?VAL, X}) -> X; <error descr="Head mismatch: should have arity 1">(A, B)</error> -> {A, B} end.
