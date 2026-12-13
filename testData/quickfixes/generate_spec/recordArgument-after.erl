-record(rec, {a}).

-spec foo(Rec :: any()) -> atom().
foo(#rec{a = 1}) -> ok.
