-module('UnresolvedMacrosFeatureUndefHeaderIncludeGuard').
-export([f/0]).
-include("UnresolvedMacrosFeatureUndefHeaderIncludeGuard.hrl").
f() -> <error descr="Unresolved macros '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>(maybe_expr).
