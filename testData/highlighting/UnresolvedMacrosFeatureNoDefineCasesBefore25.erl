-module('UnresolvedMacrosFeatureNoDefineCasesBefore25').
-export([f/0, g/0, h/0, i/0]).
-define(BODY, ?FEATURE_ENABLED(maybe_expr)).
f() -> <error descr="Unresolved macros '?FEATURE_AVAILABLE'">?FEATURE_AVAILABLE</error>(maybe_expr).
g() -> is_boolean <error descr="Unresolved macros '?FEATURE_ENABLED'">?FEATURE_ENABLED</error><error descr="'(' unexpected">(</error>maybe_expr).
h() -> <error descr="Unresolved macros '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>(a, b).
-if(?OTP_RELEASE >= 25).
i() -> ?FEATURE_ENABLED(a, b).
-else.
i() -> false.
-endif.
