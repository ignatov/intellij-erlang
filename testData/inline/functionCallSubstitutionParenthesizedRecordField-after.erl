-record(r, {cb}).

foo(X) ->
  (X#r.cb)(1).