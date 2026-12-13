-record(rec, {a}).
-define(REC, #rec).

foo<caret>(?REC{a = 1}) -> ok.
