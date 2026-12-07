-module(p).
-ifdef(TEST).
-spec f() -> ok.
-else.
-spec f() -> any().
-endif.
-export([f/0]).

f<caret>() -> ok.
