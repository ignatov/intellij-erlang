-export([f/1, g/1, mult/1, comp/1, list_op/1, send/1, bool_and/1, bool_or/1, bool_xor/1, after_case/1, after_assign/1,
         nested_unbound/1, nested_after/1, andalso_in_plus/1, plus_in_andalso/1, par/2, par_after/2, par_case/2,
         par_read_rhs/1, par_fun/2, outer/2, pat_list_op/1, match_rhs/1]).

id(X) -> X.

f(A) -> id(case A of <warning descr="Unused variable 'Y'">Y</warning> -> ok end) + <error descr="Variable 'Y' is unbound">Y</error>.

g(A) -> (<warning descr="Unused variable 'Y'">Y</warning> = A) + <error descr="Variable 'Y' is unbound">Y</error>.

mult(A) -> (<warning descr="Unused variable 'Y'">Y</warning> = A) * <error descr="Variable 'Y' is unbound">Y</error>.

comp(A) -> (<warning descr="Unused variable 'Y'">Y</warning> = A) == <error descr="Variable 'Y' is unbound">Y</error>.

list_op(A) -> (<warning descr="Unused variable 'Y'">Y</warning> = A) ++ <error descr="Variable 'Y' is unbound">Y</error>.

send(A) -> (<warning descr="Unused variable 'Y'">Y</warning> = A) ! <error descr="Variable 'Y' is unbound">Y</error>.

bool_and(A) -> (<warning descr="Unused variable 'Y'">Y</warning> = A) and <error descr="Variable 'Y' is unbound">Y</error>.

bool_or(A) -> (<warning descr="Unused variable 'Y'">Y</warning> = A) or <error descr="Variable 'Y' is unbound">Y</error>.

bool_xor(A) -> (<warning descr="Unused variable 'Y'">Y</warning> = A) xor <error descr="Variable 'Y' is unbound">Y</error>.

after_case(A) -> id(case A of Y -> ok end) + 1, Y.

after_assign(A) -> (Y = A) + 1, Y.

nested_unbound(A) -> ((<warning descr="Unused variable 'Y'">Y</warning> = A) + 1) + <error descr="Variable 'Y' is unbound">Y</error>.

nested_after(A) -> ((Y = A) + 1) + 2, Y.

andalso_in_plus(A) -> ((Y = A) andalso Y) + <error descr="Variable 'Y' is unbound">Y</error>.

plus_in_andalso(A) -> ((Y = A) + 1) andalso Y.

par(A, B) -> (Y = A) + (Y = B).

par_after(A, B) -> (Y = A) + (Y = B), Y.

par_case(A, B) -> (case A of Y -> 1 end) + (Y = B).

par_read_rhs(A) -> (<warning descr="Unused variable 'Y'">Y</warning> = A) + (W = <error descr="Variable 'Y' is unbound">Y</error>), W.

par_fun(A, B) -> (<warning descr="Unused variable 'Y'">Y</warning> = A) + fun() -> <warning descr="Unused variable 'Y'">Y</warning> = B end.

outer(A, Y) -> id(case A of Y -> ok end) + Y.

pat_list_op(L) -> "a" ++ X = L, X.

match_rhs(A) -> Y = (Y = A) + 1, Y.
