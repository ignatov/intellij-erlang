-module(m).

foo(X) ->
  Y = case X of
        a -> ok,
          ;
        b -> ok
      end,
  Y.

bar() ->
  receive
    a -> ok,
      ;
    b -> ok
  end.
