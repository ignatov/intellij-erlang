-module('UnresolvedMacrosFeatureOwnDefineArityInIfCondition').
-export([f/0]).
-define(FEATURE_ENABLED, true).
-if(<error descr="Argument mismatch for macro '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>()).
-endif.
f() -> ok.
