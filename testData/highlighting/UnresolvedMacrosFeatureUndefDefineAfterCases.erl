-module('UnresolvedMacrosFeatureUndefDefineAfterCases').
-export([f/0, g/0, h/0, i/0, j/0]).
-undef(FEATURE_AVAILABLE).
-undef(FEATURE_ENABLED).
-define(BODY, ?FEATURE_ENABLED(maybe_expr)).
f() -> <error descr="Unresolved macros '?FEATURE_AVAILABLE'">?FEATURE_AVAILABLE</error>(maybe_expr).
g() -> is_boolean <error descr="Unresolved macros '?FEATURE_ENABLED'">?FEATURE_ENABLED</error><error descr="'(' unexpected">(</error>maybe_expr).
-ifdef(DEBUG).
-export([k/0]).
k() -> ?FEATURE_ENABLED(maybe_expr).
-endif.
-define(FEATURE_AVAILABLE(X), X).
-define(FEATURE_ENABLED(X), X).
h() -> ?FEATURE_ENABLED(maybe_expr).
i() -> ?BODY.
j() -> ?FEATURE_AVAILABLE(maybe_expr).
