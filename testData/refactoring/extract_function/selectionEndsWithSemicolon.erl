foo(X) ->
    case X of
        1 -> <selection>a(), ok;</selection>
        _ -> c()
    end.

a() -> ok.
c() -> ok.
