-module(m).
-export([
  % only
  foo/0
]).
-export([foo<caret>/0]).

foo() -> ok.
