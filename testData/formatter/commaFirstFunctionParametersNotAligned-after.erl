-module(commaFirstFunctionParametersNotAligned).
-export([f/2]).

f(A
 ,B) ->
  F = fun(X
         ,Y) -> X + Y end,
  F(A,B).
