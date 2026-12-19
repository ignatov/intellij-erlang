-export([m/1, r/1, a/1, b/0, c/0, d/1, e/1, g/1, h/1, i/2, j/1, k/2, l/0, n/0, o/0, p/0, q/0, q2/0, s/0, t/1, u/1, v/0, unused_first/1, par/3, par_case/3, par_read_rhs/2, par_fun/3, foo/2, bar/1]).

-define(M(A, B), begin A, B end).

m(F) -> F(case 1 of V -> V end, <error descr="Variable 'V' is unbound">V</error>).

r(F) -> F(receive V -> V end, <error descr="Variable 'V' is unbound">V</error>).

a(F) -> F(<warning descr="Unused variable 'V'">V</warning> = 1, <error descr="Variable 'V' is unbound">V</error>).

b() -> foo(case 1 of V -> V end, <error descr="Variable 'V' is unbound">V</error>).

c() -> foo(<warning descr="Unused variable 'V'">V</warning> = 1, <error descr="Variable 'V' is unbound">V</error>).

d(F) -> F(V = 1, 2), V.

e(F) -> F(case 1 of V -> V end, 2), V.

g(F) -> F(receive V -> V end, 2), V.

h(F) -> F(begin V = 1, V end, 2).

i(F, V) -> F(case 1 of V -> V end, V).

j(F) -> F(V = 1, V = 2), V.

k(M, F) -> M:F(case 1 of V -> V end, <error descr="Variable 'V' is unbound">V</error>).

l() -> ?MODULE:foo(<warning descr="Unused variable 'V'">V</warning> = 1, <error descr="Variable 'V' is unbound">V</error>).

n() -> (fun(X, Y) -> {X, Y} end)(<warning descr="Unused variable 'V'">V</warning> = 1, <error descr="Variable 'V' is unbound">V</error>).

o() -> (<warning descr="Unused variable 'V'">V</warning> = fun(X) -> X end)(<error descr="Variable 'V' is unbound">V</error>).

p() -> (V = fun(X) -> X end)(1), V.

q() -> (<warning descr="Unused variable 'M'">M</warning> = ?MODULE):bar(<error descr="Variable 'M' is unbound">M</error>).

q2() -> (M = ?MODULE):bar(1), M.

s() -> foo(bar(<warning descr="Unused variable 'V'">V</warning> = 1), <error descr="Variable 'V' is unbound">V</error>).

t(F) -> F(if true -> <warning descr="Unused variable 'V'">V</warning> = 1 end, <error descr="Variable 'V' is unbound">V</error>).

u(F) -> F(if true -> V = 1 end, 2), V.

v() -> ?M(V = 1, V).

unused_first(F) -> F(case 1 of <warning descr="Unused variable 'V'">V</warning> -> 1 end, <error descr="Variable 'V' is unbound">V</error>).

par(F, A, B) -> F(V = A, V = B).

par_case(F, A, B) -> F(case A of V -> 1 end, V = B).

par_read_rhs(F, A) -> F(<warning descr="Unused variable 'V'">V</warning> = A, <warning descr="Unused variable 'W'">W</warning> = <error descr="Variable 'V' is unbound">V</error>).

par_fun(F, A, B) -> F(<warning descr="Unused variable 'V'">V</warning> = A, fun() -> <warning descr="Unused variable 'V'">V</warning> = B end).

foo(_, _) -> ok.
bar(X) -> X.
