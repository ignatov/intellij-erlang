strict(L) ->
  [A || A <:- L].

loose(L) ->
  [A || A <- L].
