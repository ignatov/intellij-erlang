-define(TWO, a, b).

-spec foo(any(), atom()) -> atom().
foo(x, y) -> ok;
foo(?TWO) -> error.
