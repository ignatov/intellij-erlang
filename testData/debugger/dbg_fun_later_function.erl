-module(dbg_fun_later_function).
-export([first/0, second/1, helper/1]).
first() ->
  F = fun(X) -> X + 1 end,
  F(1).
second(L) ->
  lists:foreach(fun(Y) ->
    helper(Y),
    ok
  end, L).
helper(X) ->
  X.
