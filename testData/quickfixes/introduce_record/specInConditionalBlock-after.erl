-module(p).
-export([f/0]).
-ifdef(TEST).
-spec f() -> ok.
-else.
-spec f() -> any().
-endif.
-record(state, {}).

f() -> #state{}.
