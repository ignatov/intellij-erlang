-record(r, {f}).

foo(X, Y) ->
  A = X orelse Y,
  <caret>A#r.f.
