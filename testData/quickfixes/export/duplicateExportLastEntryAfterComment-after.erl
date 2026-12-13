-module(m).
-export([
  bar/0 % x
]).
-export([foo<caret>/0]).

foo() -> ok.
bar() -> ok.
