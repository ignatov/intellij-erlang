-export([f/0, g/0, h/0]).

f() -> receive {a, <warning descr="Unused variable 'V'">V</warning>} -> ok; {b, V} -> V + 1 end.

g() -> receive {a, X} -> ok; {b, X} -> X end, X.

h() -> receive {a, X} -> ok; {b, X} -> X after 100 -> X = 0 end, X.
