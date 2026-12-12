f(X) ->
  case X of
    #{ok := V} -> g(<caret>ok, V)
  end.
