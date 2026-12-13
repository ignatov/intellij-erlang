-module(nested_in_unresolved_load_nif).

-export([f/0]).

f() -> missing_mod:load_nif(erlang:load_nif(nested_in_unresolved_load_nif, 0), 0).
