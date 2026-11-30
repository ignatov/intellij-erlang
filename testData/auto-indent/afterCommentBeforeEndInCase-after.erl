-module(m).

foo(X) ->
  case X of
    a -> ok, % next
  
      <caret>end.
