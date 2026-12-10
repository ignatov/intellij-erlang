-module('UnresolvedMacrosFeatureUndefNoDefineIfdefCases').
-export([a/0, a2/0, b/0, b2/0, c/0, d/0, e/0, f/0, g/0]).
-ifdef(FEATURE_ENABLED).
-else.
-endif.
-undef(FEATURE_ENABLED).
-ifndef(FEATURE_ENABLED).
a() -> <error descr="Unresolved macros '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>(maybe_expr).
-else.
a2() -> ?FEATURE_ENABLED(maybe_expr).
-endif.
-ifdef(FEATURE_ENABLED).
b() -> ?FEATURE_ENABLED(maybe_expr).
-elif(true).
b2() -> ?FEATURE_ENABLED(maybe_expr).
-endif.
-ifdef(NEVER).
c() -> ?FEATURE_ENABLED(maybe_expr).
-endif.
-if(true).
-else.
d() -> ?FEATURE_ENABLED(maybe_expr).
-endif.
-ifndef(FEATURE_ENABLED).
-ifdef(NEVER).
-else.
e() -> ?FEATURE_ENABLED(maybe_expr).
-endif.
-undef(FEATURE_ENABLED).
f() -> <error descr="Unresolved macros '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>(maybe_expr).
-endif.
g() -> <error descr="Unresolved macros '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>(maybe_expr).
