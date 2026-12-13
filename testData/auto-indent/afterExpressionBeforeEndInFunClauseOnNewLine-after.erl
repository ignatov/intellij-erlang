-module(m).

foo() ->
  F = fun
        (a) -> ok,
          <caret>end,
  F.
