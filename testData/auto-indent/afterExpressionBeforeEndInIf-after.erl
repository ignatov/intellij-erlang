-module(m).

foo(X) ->
  if
    X -> ok,
      <caret>end.
