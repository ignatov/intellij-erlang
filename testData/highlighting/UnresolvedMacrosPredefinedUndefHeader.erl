-module('UnresolvedMacrosPredefinedUndefHeader').
-export([f/0]).
-include("UnresolvedMacrosPredefinedUndefHeader.hrl").
f() -> <error descr="Unresolved macros '?MODULE'">?MODULE</error>.
