-module('UnresolvedMacrosFeatureOwnDefineIfdef').
-export([f/0, g/0]).
-ifdef(FEATURE_ENABLED).
-define(FEATURE_ENABLED, true).
-endif.
f() -> ?FEATURE_ENABLED.
g() -> ?FEATURE_ENABLED(maybe_expr).
