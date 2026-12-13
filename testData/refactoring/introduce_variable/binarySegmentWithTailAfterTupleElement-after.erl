f(X) ->
  case X of
    {N = 1, <<N, R/binary>>} -> g(N, R)
  end.
