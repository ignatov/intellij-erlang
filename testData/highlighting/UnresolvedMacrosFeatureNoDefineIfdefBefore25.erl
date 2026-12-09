-module('UnresolvedMacrosFeatureNoDefineIfdefBefore25').
-export([f/0]).
-ifdef(FEATURE_ENABLED).
f() -> ?FEATURE_ENABLED(maybe_expr).
-else.
f() -> false.
-endif.
