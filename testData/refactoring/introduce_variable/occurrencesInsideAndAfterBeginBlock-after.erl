f() ->
  G = g(),
  A = begin
    X = G,
    X + G
  end,
  A + G.

g() -> 1.
