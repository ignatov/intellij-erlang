-module('UnresolvedMacrosFeatureOwnDefineIfndefBefore25').
-export([f/0, g/0]).
-ifndef(FEATURE_ENABLED).
-define(FEATURE_ENABLED, true).
-endif.
f() -> ?FEATURE_ENABLED.
g() -> ?FEATURE_ENABLED().
