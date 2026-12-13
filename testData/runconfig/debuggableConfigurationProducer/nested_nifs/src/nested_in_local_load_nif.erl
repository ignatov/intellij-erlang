-module(nested_in_local_load_nif).

-export([f/0, load_nif/2]).

f() -> load_nif(erlang:load_nif(nested_in_local_load_nif, 0), 0).

load_nif(_, _) -> ok.
