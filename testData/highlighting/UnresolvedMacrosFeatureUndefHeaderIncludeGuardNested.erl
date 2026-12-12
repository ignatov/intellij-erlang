-module('UnresolvedMacrosFeatureUndefHeaderIncludeGuardNested').
-export([f/0]).
-include("UnresolvedMacrosFeatureUndefHeaderIncludeGuardNested.hrl").
f() -> <error descr="Unresolved macros '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>(maybe_expr).
