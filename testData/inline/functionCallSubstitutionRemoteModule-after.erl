-record(r, {mod}).

foo(X) ->
  (X#r.mod):bar(1).