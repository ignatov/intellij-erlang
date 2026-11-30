-module(m).

foo() ->
  receive
    a -> ok,
      <caret>;
    b -> ok
  end.
