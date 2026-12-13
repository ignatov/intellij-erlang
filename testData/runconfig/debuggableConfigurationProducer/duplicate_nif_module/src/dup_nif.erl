-module(dup_nif).

-export([f/0]).

f() -> erlang:load_nif(dup_nif, 0).
