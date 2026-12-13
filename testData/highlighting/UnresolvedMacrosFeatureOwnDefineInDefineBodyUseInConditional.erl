-module('UnresolvedMacrosFeatureOwnDefineInDefineBodyUseInConditional').
-export([f/0]).
-define(FEATURE_ENABLED(A, B), {A, B}).
-define(X, ?FEATURE_ENABLED(maybe_expr)).
f() -> ?X.
-undef(FEATURE_ENABLED).
-ifdef(NOPE).
-export([g/0]).
g() -> ?X.
-endif.
