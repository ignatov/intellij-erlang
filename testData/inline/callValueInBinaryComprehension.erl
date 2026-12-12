foo(L) ->
  A = g(),
  << <caret>A || _ <- L >>.

g() -> 1.
