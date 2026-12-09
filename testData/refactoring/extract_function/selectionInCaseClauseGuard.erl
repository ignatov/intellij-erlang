foo(X) ->
    case X of
        {a, Y} when <selection>Y > 0</selection> -> Y;
        _ -> none
    end.
