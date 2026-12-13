-module('UnresolvedMacrosPredefinedUndef').
-export([f/0]).
-undef(MODULE).
f() -> <error descr="Unresolved macros '?MODULE'">?MODULE</error>.
