-module('UnboundMapKeyInGeneratorPattern').
-export([f/1, g/1]).

f(L) -> [V || #{<error descr="Variable 'K' is unbound">K</error> := V, <error descr="Variable 'V' is unbound">V</error> := <warning descr="Unused variable 'K'">K</warning>} <- L].
g(L) -> [<error descr="Variable 'K' is unbound">K</error> || #{<error descr="Variable 'K' is unbound">K</error> := _} <- L].
