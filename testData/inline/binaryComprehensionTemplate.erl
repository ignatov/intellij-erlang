foo(L) ->
  A = list_to_binary(L),
  << <caret>A || _ <- L >>.