f() ->
  begin
    X = g(),
    XN = X + 1,
    XN
  end.

g() -> 1.
