-module('UnresolvedMacrosFeatureUndefHeaderIncludeGuardDefined').
-export([f/0]).
-define(H, 1).
-include("UnresolvedMacrosFeatureUndefHeaderIncludeGuardDefined.hrl").
f() -> ?FEATURE_ENABLED(maybe_expr).
