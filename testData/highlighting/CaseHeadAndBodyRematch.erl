-export([i/2]).

i(X, F) ->
  case X = F() of
    _ -> X = 1
  end.
