-module('UnresolvedMacrosFeatureUndefNoDefineInDefineBodyRedefined').
-export([f/0, g/0, h/0, i/0]).
-undef(FEATURE_ENABLED).
-define(B, ?FEATURE_ENABLED(maybe_expr)).
-undef(B).
-define(B, ok).
f() -> ?B.
-define(D, ?FEATURE_ENABLED(maybe_expr)).
-define(D(X), X).
g() -> ?D(1).
-define(E, ?FEATURE_ENABLED(maybe_expr)).
-undef(E).
-define(C, ?E).
-define(E, ok).
h() -> ?C.
-define(G, <error descr="Unresolved macros '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>(maybe_expr)).
-define(G(X), X).
i() -> {?G(1), ?G}.
