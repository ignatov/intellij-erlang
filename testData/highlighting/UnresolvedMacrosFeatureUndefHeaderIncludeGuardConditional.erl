-module('UnresolvedMacrosFeatureUndefHeaderIncludeGuardConditional').
-export([f/0]).
-include("UnresolvedMacrosFeatureUndefHeaderIncludeGuardConditional.hrl").
f() -> ?FEATURE_ENABLED(maybe_expr).
