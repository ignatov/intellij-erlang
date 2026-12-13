-module(m).

foo() ->
  F = fun(a) -> ok,
        <caret>;
         (b) -> ok
      end,
  F.
