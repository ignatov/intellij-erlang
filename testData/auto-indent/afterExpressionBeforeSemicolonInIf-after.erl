-module(m).

foo(X) ->
  if
    X -> ok,
      <caret>;
    true -> ok
  end.
