-record(r, {mod}).

foo(X) ->
  M = X#r.mod,
  <caret>M:bar(1).