-module('UnresolvedMacrosFeatureNoDefineBefore25').
-export([f/0, g/0]).
f() -> <error descr="Unresolved macros '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>(maybe_expr).
g() -> <error descr="Unresolved macros '?'FEATURE_ENABLED''">?'FEATURE_ENABLED'</error>(maybe_expr).
