-ifdef(debug).
-define(LEVEL, debug).
-else.
-define(LEVEL, info).
-endif.
-spec level() -> atom().
level() -> ?LEVEL.
