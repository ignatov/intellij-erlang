-module(m).

foo(X) ->
  case X of
    a -> ok, % c
      ;
    b -> ok
  end.
