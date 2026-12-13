-module('UnresolvedMacrosFeatureOwnDefineIfdefElif').
-export([f/0]).
-ifdef(FEATURE_ENABLED).
-elif(true).
-define(FEATURE_ENABLED, x).
-endif.
f() -> <error descr="Argument mismatch for macro '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>.
