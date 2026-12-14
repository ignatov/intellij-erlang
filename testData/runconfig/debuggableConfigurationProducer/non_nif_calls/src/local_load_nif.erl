-module(local_load_nif).

-export([f/0, load_nif/2]).

f() -> load_nif(local_load_nif, 0).

load_nif(_, _) -> ok.
