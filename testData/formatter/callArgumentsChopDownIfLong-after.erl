-module(callArgumentsChopDownIfLong).
-export([f/0]).

f() ->
  g(
    first_argument,
    second_argument,
    third_argument),
  g(a, b, c).

g(A, B, C) -> {A, B, C}.
