foo(X) ->
    case X of
        {a, <caret>Y} -> Y;
        _ -> none
    end.
