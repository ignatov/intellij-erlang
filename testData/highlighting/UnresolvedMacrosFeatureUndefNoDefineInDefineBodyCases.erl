-module('UnresolvedMacrosFeatureUndefNoDefineInDefineBodyCases').
-export([f/0, g/0, h/0, i/0]).
-undef(FEATURE_ENABLED).
-ifdef(NOPE).
-undef(FEATURE_AVAILABLE).
-endif.
-undef(MODULE).
-define(UNUSED, ?FEATURE_ENABLED(maybe_expr)).
-define(B, <error descr="Unresolved macros '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>(maybe_expr)).
-define(C, ?B).
-define(ARGS, <error descr="Unresolved macros '?FEATURE_ENABLED'">?FEATURE_ENABLED</error>(a, b)).
-define(MAYBE, ?FEATURE_AVAILABLE(maybe_expr)).
-define(MOD, <error descr="Unresolved macros '?MODULE'">?MODULE</error>).
-define(L, ?LINE).
-define(COND, ?FEATURE_ENABLED(maybe_expr)).
f() -> ?C.
g() -> {?ARGS, ?MAYBE}.
h() -> {?MOD, ?L}.
-ifdef(NOPE).
-export([j/0]).
j() -> ?COND.
-endif.
i() -> ok.
