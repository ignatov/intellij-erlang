-export([f/0]).

f() ->
  try ok catch error:<warning descr="Unused variable 'R'">R</warning> -> ok end,
  <error>R</error> = 1,
  R.
