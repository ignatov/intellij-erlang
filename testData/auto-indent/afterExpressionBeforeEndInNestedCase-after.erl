-module(m).

foo(X, Y) ->
  case X of
    a ->
      case Y of
        b -> ok,
          <caret>end
  end.
