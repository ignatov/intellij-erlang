-module('CaseInComprehensionFilter').
-export([f/1, pattern_binding/1, generator_shadows_case/1, map_comp/1, binary_comp/1, unused/1]).
f(L) ->
    [R || X <- L, case X of 1 -> R = a; _ -> R = b end =/= c, R =/= d].

pattern_binding(L) ->
    [R || X <- L, case X of {ok, R} -> true; {alt, R} -> true end, R =/= d].

generator_shadows_case(L) ->
    [S || X <- L, S <- case X of 1 -> <warning descr="Unused variable 'S'">S</warning> = [1]; _ -> <warning descr="Unused variable 'S'">S</warning> = [2] end].

map_comp(L) ->
    #{X => R || X <- L, case X of 1 -> R = a; _ -> R = b end =/= c, R =/= d}.

binary_comp(L) ->
    << <<R>> || <<X>> <= L, case X of 1 -> R = 1; _ -> R = 2 end =/= 0, R =/= 3 >>.

unused(L) ->
    [X || X <- L, case X of 1 -> <warning descr="Unused variable 'R'">R</warning> = a; _ -> <warning descr="Unused variable 'R'">R</warning> = b end =/= c].
