-export([f/0, g/2, h/1]).

f() ->
  case <error descr="Variable 'X' is unbound">X</error> of
    _ -> X = 1, X
  end.

g(X, F) ->
  case (case X = F() of _ -> X = 1 end) of
    _ -> X = 2
  end.

h(F) ->
  case X = F() of
    _ -> X
  end,
  X.
