-module(m).

foo(X) ->
  Y = case X of
        a -> ok,
          <caret>;
        b -> ok
      end,
  Y.
