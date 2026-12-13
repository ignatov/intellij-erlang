-module(nested_in_non_nif).

-export([f/0]).

f() ->
  helper(erlang:load_nif(nested_in_non_nif, 0)),
  after_call().

helper(X) -> X.

after_call() -> ok.
