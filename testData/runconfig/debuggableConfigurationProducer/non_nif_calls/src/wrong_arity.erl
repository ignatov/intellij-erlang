-module(wrong_arity).

-export([f/0]).

f() ->
  helper(),
  erlang:load_nif(wrong_arity),
  erlang:load_nif(wrong_arity, 0, 1).

helper() -> ok.
