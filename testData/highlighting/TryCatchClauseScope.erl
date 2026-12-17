-export([f/0]).

f() -> try ok catch error:R -> R; throw:<warning descr="Unused variable 'R'">R</warning> -> ok end.
