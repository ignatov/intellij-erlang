-module('UnresolvedMacrosFeatureOwnDefineInDefineBodyUndefThenUse').
-export([f/0]).
-define(FEATURE_ENABLED(A, B), {A, B}).
-define(X, <error descr="Argument mismatch for macro '?FEATURE_ENABLED': no definition takes 1 argument">?FEATURE_ENABLED</error>(maybe_expr)).
-undef(FEATURE_ENABLED).
f() -> ?X.
