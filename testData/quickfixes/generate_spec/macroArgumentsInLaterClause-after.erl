-define(TWO, a, b).

-spec foo(atom(), atom()) -> atom().
foo(x, y) -> ok;
foo(?TWO) -> error.
