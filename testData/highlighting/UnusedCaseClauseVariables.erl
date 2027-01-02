-module('UnusedCaseClauseVariables').
-export([unused_later/1, exported/1, exported_and_used/1, guard_use/1, repeated_pattern/1, body_bound/1, fun_in_other_clause/1, if_in_case_clause/2, receive_unused_first/0, receive_exported/0]).

unused_later(A) ->
    case A of
        {Y} -> Y;
        [<warning descr="Unused variable 'Y'">Y</warning>] -> 1
    end.

exported(A) ->
    case A of
        {Y} -> 1;
        [Y] -> 2
    end,
    Y.

exported_and_used(A) ->
    case A of
        {Y} -> 1;
        [Y] -> Y
    end,
    Y.

guard_use(A) ->
    case A of
        {Y} when Y > 0 -> 1;
        [<warning descr="Unused variable 'Y'">Y</warning>] -> 2
    end.

repeated_pattern(A) ->
    case A of
        {Y, Y} -> 1;
        [<warning descr="Unused variable 'Y'">Y</warning>] -> 2
    end.

body_bound(A) ->
    case A of
        1 -> <warning descr="Unused variable 'Y'">Y</warning> = 1;
        2 -> Y = 2, Y
    end.

fun_in_other_clause(A) ->
    case A of
        {<warning descr="Unused variable 'Y'">Y</warning>} -> 1;
        [Y] -> fun() -> Y end
    end.

if_in_case_clause(A, B) ->
    case A of
        1 ->
            if B -> Y = 1;
               true -> Y = 2
            end,
            Y;
        2 -> ok
    end.

receive_unused_first() ->
    receive
        {a, <warning descr="Unused variable 'X'">X</warning>} -> ok;
        {b, X} -> X
    end.

receive_exported() ->
    receive
        {a, X} -> ok;
        {b, X} -> ok
    end,
    X.
