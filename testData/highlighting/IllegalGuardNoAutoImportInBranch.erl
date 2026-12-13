-export([g/1]).
-ifdef(FOO).
-compile(no_auto_import).
-endif.

g(X) when is_integer(X), tuple_size(X) > 0 -> ok.
