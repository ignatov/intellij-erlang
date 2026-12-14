-module(unresolved_load_nif).

-export([f/0]).

f() -> missing_mod:load_nif(unresolved_load_nif, 0).
