-module(a).
-export([bar/0, '?foo'/0]).
-define(foo, bar).
-spec ?foo() -> ok.
bar() -> ok.
-spec '?foo'() -> atom().
'?foo'() -> ok.
