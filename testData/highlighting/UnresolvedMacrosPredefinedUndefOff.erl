-module('UnresolvedMacrosPredefinedUndefOff').
-export([f/0]).
-undef(MODULE).
f() -> ?MODULE.
