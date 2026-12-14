-module('CaseInComprehensionFilter').
-export([f/1, pattern_binding/1, generator_shadows_case/1, generator_rhs_local/1, outside_comprehension_local/1, outer_case_used_in_comp/2, sibling_clause_nested_case/2, map_comp/1, binary_comp/1, unused/1]).
f(L) ->
    [R || X <- L, case X of 1 -> R = a; _ -> R = b end =/= c, R =/= d].

pattern_binding(L) ->
    [R || X <- L, case X of {ok, R} -> true; {alt, R} -> true end, R =/= d].

generator_shadows_case(L) ->
    [S || X <- L, S <- case X of 1 -> <warning descr="Unused variable 'S'">S</warning> = [1]; _ -> <warning descr="Unused variable 'S'">S</warning> = [2] end].

generator_rhs_local(L) ->
    [{X, R} || X <- case L of [] -> <warning descr="Unused variable 'R'">R</warning> = [1]; _ -> <warning descr="Unused variable 'R'">R</warning> = [2] end, R = true].

outside_comprehension_local(L) ->
    [X || X <- L, case X of 1 -> <warning descr="Unused variable 'R'">R</warning> = a; _ -> <warning descr="Unused variable 'R'">R</warning> = b end =/= c],
    R = ok,
    R.

outer_case_used_in_comp(A, L) ->
    case A of 1 -> R = a; _ -> R = b end,
    [{X, R} || X <- L].

sibling_clause_nested_case(A, B) ->
    case A of
        1 -> <warning descr="Unused variable 'R'">R</warning> = a;
        _ -> case B of b -> <error descr="Variable 'R' is unbound">R</error> end
    end.

map_comp(L) ->
    #{X => R || X <- L, case X of 1 -> R = a; _ -> R = b end =/= c, R =/= d}.

binary_comp(L) ->
    << <<R>> || <<X>> <= L, case X of 1 -> R = 1; _ -> R = 2 end =/= 0, R =/= 3 >>.

unused(L) ->
    [X || X <- L, case X of 1 -> <warning descr="Unused variable 'R'">R</warning> = a; _ -> <warning descr="Unused variable 'R'">R</warning> = b end =/= c].
