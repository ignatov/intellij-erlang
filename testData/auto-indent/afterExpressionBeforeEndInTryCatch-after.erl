-module(m).

foo() ->
  try bar()
  catch
    _:_ -> ok,
      <caret>end.
