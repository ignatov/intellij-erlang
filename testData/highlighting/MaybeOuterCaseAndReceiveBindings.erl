-module('MaybeOuterCaseAndReceiveBindings').
-export([from_case/1, from_receive/0, from_case_in_else/1, from_receive_in_else/0, nested_maybe/1]).

from_case(A) ->
    case A of
        a -> X = 1;
        _ -> X = 2
    end,
    maybe X end.

from_receive() ->
    receive
        {a, X} -> ok;
        {b, X} -> X
    end,
    maybe X end.

from_case_in_else(A) ->
    case A of
        a -> X = 1;
        _ -> X = 2
    end,
    maybe ok else _ -> X end.

from_receive_in_else() ->
    receive
        a -> X = 1;
        _ -> X = 2
    end,
    maybe ok else _ -> X end.

nested_maybe(A) ->
    maybe
        case A of
            a -> X = 1;
            _ -> X = 2
        end,
        maybe X end
    end.
