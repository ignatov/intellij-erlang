-module('UnresolvedMacrosFeatureUndefNoDefineInDefineBody').
-export([f/0]).
-undef(FEATURE_ENABLED).
-define(B, <error descr="Unresolved macros '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>(maybe_expr)).
f() -> ?B.
