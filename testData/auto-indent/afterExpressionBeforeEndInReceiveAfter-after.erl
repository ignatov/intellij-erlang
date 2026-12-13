-module(m).

foo() ->
  receive
    a -> ok
  after
    100 -> ok,
      <caret>end.
