-export([f/0]).

f() -> receive {a, X} -> ok; {b, X} -> X end, X.
