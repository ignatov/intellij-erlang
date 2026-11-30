-module(m).

foo() ->
  receive
    a ->
      ok,
      <caret>.
