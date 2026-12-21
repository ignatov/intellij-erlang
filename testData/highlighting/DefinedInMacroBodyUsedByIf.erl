-module('DefinedInMacroBodyUsedByIf').
-export([f/0]).
-define(HAS(M), defined(M)).
-if(?HAS(DEBUG)).
-define(X, debug).
-else.
-define(X, nodebug).
-endif.
f() -> ?X.
