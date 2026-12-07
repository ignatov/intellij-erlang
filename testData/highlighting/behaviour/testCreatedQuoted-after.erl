-module(testCreatedQuoted).

-behaviour(bQuoted).

-export(['my-cb'/1]).

'my-cb'(_) ->
  erlang:error(not_implemented).