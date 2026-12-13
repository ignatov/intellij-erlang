-module(m).

foo() ->
  fun
    (a) -> ok,
      <caret>;
    (b) -> ok
  end.
