-module('UnresolvedMacrosBeamBare').
-export([f/0]).
f() -> is_boolean ?BEAM<error descr="'(' unexpected">(</error>x).
