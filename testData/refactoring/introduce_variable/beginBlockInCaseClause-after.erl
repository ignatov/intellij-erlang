f(Y) ->
  case Y of
    1 ->
      begin
        X = g(),
        XN = X + 1,
        XN
      end;
    _ -> 0
  end.

g() -> 1.
