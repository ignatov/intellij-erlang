-module('UnresolvedMacrosFeatureUndefNoDefineElifAfterTaken').
-export([f/0, g/0]).
-undef(FEATURE_ENABLED).
-ifndef(FEATURE_ENABLED).
-elif(?FEATURE_ENABLED(maybe_expr)).
f() -> ok.
-else.
g() -> ko.
-endif.
