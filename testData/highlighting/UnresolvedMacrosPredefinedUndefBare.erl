-module('UnresolvedMacrosPredefinedUndefBare').
-export([f/0]).
-undef(MODULE).
f() -> foo<error descr="Unresolved macros '?MODULE'">?MODULE</error><error descr="'.' unexpected">.</error>
