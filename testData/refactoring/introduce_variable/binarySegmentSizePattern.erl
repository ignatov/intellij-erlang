f(X) ->
  case X of
    <<V:<caret>8, R/binary>> -> g(8, V, R)
  end.
