-module(foo).

-export(['case'/0]).

'case'() ->
  erlang:error(not_implemented).