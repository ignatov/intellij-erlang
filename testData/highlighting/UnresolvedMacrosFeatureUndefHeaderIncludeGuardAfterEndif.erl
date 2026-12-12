-module('UnresolvedMacrosFeatureUndefHeaderIncludeGuardAfterEndif').
-export([f/0]).
-include("UnresolvedMacrosFeatureUndefHeaderIncludeGuardAfterEndif.hrl").
f() -> ?FEATURE_ENABLED(maybe_expr).
