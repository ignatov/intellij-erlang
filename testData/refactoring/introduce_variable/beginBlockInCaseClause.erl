f(Y) ->
  case Y of
    1 ->
      begin
        X = g(),
        <selection>X + 1</selection>
      end;
    _ -> 0
  end.

g() -> 1.
