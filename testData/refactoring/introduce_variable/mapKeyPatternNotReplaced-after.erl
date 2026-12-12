f(X) ->
  case X of
    #{ok := V} -> <caret>Ok = ok,
      g(Ok, V)
  end.
