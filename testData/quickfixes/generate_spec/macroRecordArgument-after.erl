-record(rec, {a}).
-define(REC, #rec).

-spec foo(any()) -> atom().
foo(?REC{a = 1}) -> ok.
