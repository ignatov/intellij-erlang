strict(L) ->
  [A || A <:- L].

loose(L) ->
  [A || A <- L].

strict_binary(B) ->
  [A || <<A>> <:= B].
