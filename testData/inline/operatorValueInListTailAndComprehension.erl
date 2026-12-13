foo(L) ->
  A = 1 + 2,
  [<caret>A | [A || _ <- L]].
