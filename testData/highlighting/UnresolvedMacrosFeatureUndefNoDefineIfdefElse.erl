-module('UnresolvedMacrosFeatureUndefNoDefineIfdefElse').
-export([f/0]).
-undef(FEATURE_ENABLED).
-ifdef(FEATURE_ENABLED).
-else.
f() -> <error descr="Unresolved macros '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>(maybe_expr).
-endif.
