-compile([{no_auto_import, [{max, 2}]}, export_all, {inline, [g/1]}, {nowarn_unused_type, [abs/1]}, {no_auto_import, [abs]}]).
-compile([{no_auto_import, [{abs, 1, 2}, {"abs", 1}, {abs, one}]}, {no_auto_import}, {no_auto_import, abs}, {"no_auto_import", [abs/1]}, []]).
-ifdef(FOO).
-compile(no_auto_import).
-endif.

f(X) when abs(X) > 0 -> ok.
g(X) -> X.
