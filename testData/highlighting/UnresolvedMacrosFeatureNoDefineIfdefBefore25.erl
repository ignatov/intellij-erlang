-module('UnresolvedMacrosFeatureNoDefineIfdefBefore25').
-ifdef(FEATURE_ENABLED).
-export([f/0]).
f() -> ?FEATURE_ENABLED(maybe_expr).
-endif.
