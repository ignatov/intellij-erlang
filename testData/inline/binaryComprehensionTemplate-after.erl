foo(L) ->
  <<(list_to_binary(L)) || _ <- L >>.