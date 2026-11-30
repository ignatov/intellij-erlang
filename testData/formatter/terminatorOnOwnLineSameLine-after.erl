-module(m).

foo() ->
  F = fun(a) -> ok,
        ;
        (b) -> ok
      end,
  F.

bar(X) ->
  case X of a -> ok,
    ; b -> ok end.
