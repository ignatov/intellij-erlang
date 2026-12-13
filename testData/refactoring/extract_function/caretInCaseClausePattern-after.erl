foo(X) ->
  case_x(X).

case_x(X) ->
  case X of
    {a, Y} -> Y;
    _ -> none
  end.
