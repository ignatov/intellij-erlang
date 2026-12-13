f() ->
  A = begin
    X = g(),
    X + <selection>g()</selection>
  end,
  A + g().

g() -> 1.
