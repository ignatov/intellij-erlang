-module('UnresolvedMacrosFeatureOwnDefineConditionalUndefInHeader').
-export([f/0]).
-include("UnresolvedMacrosFeatureOwnDefineConditionalUndefInHeader.hrl").
-define(FEATURE_ENABLED(A, B), {A, B}).
f() -> {?FEATURE_ENABLED(maybe_expr), ?FEATURE_ENABLED(a, b)}.
