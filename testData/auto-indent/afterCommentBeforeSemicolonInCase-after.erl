-module(m).

foo(X) ->
  case X of
    a -> ok, % c
    
      <caret>;
    b -> ok
  end.
