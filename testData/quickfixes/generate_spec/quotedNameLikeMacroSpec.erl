-module(a).
-export([bar/0, '?foo'/0]).
-define(foo, bar).
-spec ?foo() -> ok.
bar() -> ok.
'?f<caret>oo'() -> ok.
