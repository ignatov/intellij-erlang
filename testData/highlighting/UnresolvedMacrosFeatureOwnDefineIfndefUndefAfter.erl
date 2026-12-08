-module('UnresolvedMacrosFeatureOwnDefineIfndefUndefAfter').
-export([f/0]).
-ifndef(FEATURE_ENABLED).
-define(FEATURE_ENABLED, true).
-endif.
f() -> <error descr="Argument mismatch for macro '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>.
-undef(FEATURE_ENABLED).
