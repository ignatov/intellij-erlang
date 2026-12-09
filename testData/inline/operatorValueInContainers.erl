foo() ->
  A = 1 + 2,
  case <caret>A of
    _ -> {A, [A, 1]}
  end.