-module('MaybeScopeIsolation').
-export([else_body/1, else_sibling/1, else_after/1, else_in_case/1, plain_match/1, match_rhs/1,
         case_in_maybe/1, case_in_maybe_after/1, lc_qualifier/1, case_branches/1]).

else_body(A) ->
    maybe
        <warning descr="Unused variable 'X'">X</warning> ?= A,
        ok
    else
        _ -> <error descr="Variable 'X' is unbound">X</error>
    end.

else_sibling(A) ->
    maybe
        ok ?= A
    else
        X -> X;
        _ -> <error descr="Variable 'X' is unbound">X</error>
    end.

else_after(A) ->
    maybe
        ok ?= A
    else
        X -> X
    end,
    <error descr="Variable 'X' is unbound">X</error>.

else_in_case(A) ->
    case A of
        1 ->
            maybe
                ok ?= A
            else
                X -> X
            end;
        _ -> ok
    end,
    <error descr="Variable 'X' is unbound">X</error>.

plain_match(A) ->
    maybe <warning descr="Unused variable 'X'">X</warning> = A, ok end,
    <error descr="Variable 'X' is unbound">X</error>.

match_rhs(A) ->
    Y = maybe X ?= A, X end,
    {Y, <error descr="Variable 'X' is unbound">X</error>}.

case_in_maybe(A) ->
    maybe
        case A of
            1 -> Y = 1;
            _ -> Y = 2
        end,
        Y
    end.

case_in_maybe_after(A) ->
    maybe
        case A of
            1 -> <warning descr="Unused variable 'Y'">Y</warning> = 1;
            _ -> <warning descr="Unused variable 'Y'">Y</warning> = 2
        end
    end,
    <error descr="Variable 'Y' is unbound">Y</error>.

lc_qualifier(A) ->
    [<error descr="Variable 'X' is unbound">X</error> || _ <- maybe <warning descr="Unused variable 'X'">X</warning> ?= A, [1] end].

case_branches(A) ->
    case A of
        1 -> maybe <warning descr="Unused variable 'X'">X</warning> ?= A, ok end;
        _ -> X = 1, X
    end.
