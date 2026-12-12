-module('UnresolvedMacrosPredefinedUndefNotReported').
-export([f/0, g/0]).
-ifdef(NEVER).
-undef(FILE).
-endif.
f() -> ?FILE.
-undef(MODULE).
-define(MODULE, m).
g() -> ?MODULE.
-undef(MACHINE).
-ifdef(MACHINE).
-export([h/0]).
h() -> ?MACHINE.
-endif.
