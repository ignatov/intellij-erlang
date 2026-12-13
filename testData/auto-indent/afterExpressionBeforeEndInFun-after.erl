-module(m).

foo() ->
  F = fun(X) -> ok,
        <caret>end,
  F.
