-module('UnresolvedMacrosFeatureOwnDefineIfndefUndef').
-export([f/0]).
-undef(FEATURE_ENABLED).
-ifndef(FEATURE_ENABLED).
-define(FEATURE_ENABLED, true).
-endif.
f() -> ?FEATURE_ENABLED().
