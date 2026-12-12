-module('UnresolvedMacrosFeatureOwnDefineIfndefElse').
-export([f/0, g/0]).
-ifndef(FEATURE_AVAILABLE).
-define(FEATURE_AVAILABLE(), a).
-else.
-define(FEATURE_AVAILABLE, b).
-endif.
f() -> ?FEATURE_AVAILABLE.
g() -> <error descr="Argument mismatch for macro '?FEATURE_AVAILABLE'">?FEATURE_AVAILABLE</error>().
