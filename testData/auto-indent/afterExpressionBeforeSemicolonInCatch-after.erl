-module(m).

foo() ->
  try ok
  catch
    a -> ok,
      <caret>;
    b -> ok
  end.
