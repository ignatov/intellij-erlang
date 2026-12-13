foo(L) -> [X || X <- L, x_n(X)].

x_n(X) ->
  X > 0.
