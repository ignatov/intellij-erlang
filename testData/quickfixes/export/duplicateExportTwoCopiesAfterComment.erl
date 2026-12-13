-module(m).
-export([
  % a
  foo/0,
  foo/0
]).
-export([foo<caret>/0]).

foo() -> ok.
