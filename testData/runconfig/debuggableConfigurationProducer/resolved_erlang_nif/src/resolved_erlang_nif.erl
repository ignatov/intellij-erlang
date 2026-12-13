-module(resolved_erlang_nif).

-export([resolved_erlang_nif/0]).

resolved_erlang_nif() -> erlang:load_nif(resolved_erlang_nif, 0).
