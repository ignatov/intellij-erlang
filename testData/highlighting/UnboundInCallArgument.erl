-export([m/1, r/1]).

m(F) -> F(case 1 of V -> V end, <error descr="Variable 'V' is unbound">V</error>).

r(F) -> F(receive V -> V end, <error descr="Variable 'V' is unbound">V</error>).
