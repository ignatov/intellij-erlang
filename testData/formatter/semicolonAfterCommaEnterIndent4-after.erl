-module(m).

foo(X) ->
    case X of
        a -> ok,
            <caret>;
        b -> ok
    end.
