-module(m).
-export([
  % only
]).
-export([foo<caret>/0]).

foo() -> ok.
