-export([
    nested_tuple/0, nested_list/0, nested_bin/0, nested_map/0,
    named_first/0, named_second/0,
    match_single/0, match_multi/0,
    multi_arg_mismatch_first/0, multi_arg_mismatch_second/0,
    macro_arg_in_call/0, alias_macro/0, single_ifdef/0
]).
-define(ONE, X).
-define(VAL, 1).
-define(ARGS, X, Y).
-define(MATCH_ARGS, 1, Y).
-define(ID(Z), Z).
-define(ALIAS, ?ARGS).
-ifdef(MAYBE_FLAG).
-define(SINGLE_COND, X).
-endif.

nested_tuple() ->
    fun({?ARGS}) -> 1; <error descr="Head mismatch: should have arity 1">(A, B)</error> -> {A, B} end.
nested_list() ->
    fun([?ARGS]) -> 1; <error descr="Head mismatch: should have arity 1">(A, B)</error> -> {A, B} end.
nested_bin() ->
    fun(<<?VAL:8>>) -> 1; <error descr="Head mismatch: should have arity 1">(A, B)</error> -> {A, B} end.
nested_map() ->
    fun(#{k := ?VAL}) -> 1; <error descr="Head mismatch: should have arity 1">(A, B)</error> -> {A, B} end.
named_first() ->
    fun F(?ONE) -> F(1); <error descr="Head mismatch: should have arity 1">F(A, B)</error> -> {A, B} end.
named_second() ->
    fun F(A, B) -> {A, B}; <error descr="Head mismatch: should have arity 2">F(?ONE)</error> -> F(1, 2) end.
match_single() ->
    fun(X = ?VAL) -> X; <error descr="Head mismatch: should have arity 1">(A, B)</error> -> {A, B} end.
match_multi() ->
    fun(X = ?MATCH_ARGS) -> {X, Y}; (A, B) -> {A, B} end.
multi_arg_mismatch_first() ->
    fun(?ARGS) -> ok; <error descr="Head mismatch: should have arity 2">(A)</error> -> A end.
multi_arg_mismatch_second() ->
    fun(A) -> A; <error descr="Head mismatch: should have arity 1">(?ARGS)</error> -> ok end.
macro_arg_in_call() ->
    fun(?ID(?ARGS)) -> ok; (A, B) -> {A, B} end.
alias_macro() ->
    fun(?ALIAS) -> ok; (A, B) -> {A, B} end.
single_ifdef() ->
    fun(?SINGLE_COND) -> 1; (A, B) -> {A, B} end.
