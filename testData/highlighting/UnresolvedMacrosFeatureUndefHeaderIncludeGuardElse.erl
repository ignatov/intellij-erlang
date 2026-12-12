-module('UnresolvedMacrosFeatureUndefHeaderIncludeGuardElse').
-export([f/0]).
-include("UnresolvedMacrosFeatureUndefHeaderIncludeGuardElse.hrl").
f() -> ?FEATURE_ENABLED(maybe_expr).
