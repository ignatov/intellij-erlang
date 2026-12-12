-record(r, {cb}).

foo(X) ->
  F = (X#r.cb),
  <caret>F(1).