-export([f/1, g/1]).

id(X) -> X.

f(A) -> id(case A of <warning descr="Unused variable 'Y'">Y</warning> -> ok end) + <error descr="Variable 'Y' is unbound">Y</error>.

g(A) -> (<warning descr="Unused variable 'Y'">Y</warning> = A) + <error descr="Variable 'Y' is unbound">Y</error>.
