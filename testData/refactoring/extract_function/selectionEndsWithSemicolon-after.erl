foo(X) ->
    case X of
        1 -> ok();
        _ -> c()
    end.

ok() ->
  a(),
  ok.

a() -> ok.
c() -> ok.
