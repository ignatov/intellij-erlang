-module('UnresolvedMacrosFeatureOwnDefineInDefineBodyUnusedMacro').
-export([f/0, g/0]).
-define(FEATURE_ENABLED(A, B), {A, B}).
-define(X, ?FEATURE_ENABLED(maybe_expr)).
-define(Y, ?X).
f() -> ?X.
-undef(FEATURE_ENABLED).
g() -> ok.
