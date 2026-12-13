-module('UnresolvedMacrosFeatureOwnDefineOneArityBefore25').
-export([f/0]).
-define(FEATURE_ENABLED(A), {A}).
-define(FEATURE_AVAILABLE(A), {A}).
f() -> {?FEATURE_ENABLED(x), ?FEATURE_AVAILABLE(y)}.
