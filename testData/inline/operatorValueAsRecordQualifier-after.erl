-record(r, {f}).

foo(X, Y) ->
  (X orelse Y)#r.f.
