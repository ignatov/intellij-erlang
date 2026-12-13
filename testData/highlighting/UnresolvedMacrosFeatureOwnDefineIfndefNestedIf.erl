-module('UnresolvedMacrosFeatureOwnDefineIfndefNestedIf').
-export([f/0]).
-ifndef(FEATURE_ENABLED).
-if(false).
-elif(true).
-endif.
-endif.
-define(FEATURE_ENABLED, x).
f() -> ?FEATURE_ENABLED.
