-module(p).
-ifdef(TEST).
-spec f() -> ok.
-else.
-spec f() -> any().
-endif.
f<caret>() -> ok.
