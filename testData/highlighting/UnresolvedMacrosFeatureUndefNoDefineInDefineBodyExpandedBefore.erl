-module('UnresolvedMacrosFeatureUndefNoDefineInDefineBodyExpandedBefore').
-export([f1/0, g1/0, f2/0, g2/0, f16/0, g16/0, f3/0, f4/0, f28/0, f/0, g/0]).
-define(B1, ?FEATURE_ENABLED(maybe_expr)).
f1() -> ?B1.
-define(B2, ?FEATURE_ENABLED(maybe_expr)).
f2() -> ?B2.
-define(B16, ?FEATURE_ENABLED(maybe_expr)).
f16() -> ?B16.
-define(B, <error descr="Unresolved macros '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>(maybe_expr)).
f() -> ?B.
-undef(FEATURE_ENABLED).
g() -> ?B.
-undef(B1).
-define(B1, ok).
g1() -> ?B1.
-define(B2(X), X).
g2() -> ?B2(1).
-undef(B16).
-define(C16, ?B16).
-define(B16, ok).
g16() -> ?C16.
-define(B3, ?FEATURE_ENABLED(maybe_expr)).
-define(W(X), ok).
f3() -> ?W(?B3).
-define(B4, ?FEATURE_ENABLED(maybe_expr)).
-define(S(X), ??X).
f4() -> ?S(?B4).
-define(B28, ?FEATURE_ENABLED(maybe_expr)).
-define(C28, ?W(?B28)).
f28() -> ?C28.
