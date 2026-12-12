f(X) ->
  case X of
    #{<caret>ok := V} -> g(ok, V)
  end.
