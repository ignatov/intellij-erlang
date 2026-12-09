-module('UnresolvedMacrosFeatureNoDefineOffBefore25').
-export([f/0]).
f() -> ?FEATURE_ENABLED(maybe_expr).
