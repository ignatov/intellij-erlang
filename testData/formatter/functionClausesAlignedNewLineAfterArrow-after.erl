-module(functionClausesAlignedNewLineAfterArrow).
-export([f/1]).

f(1) ->
  one;
f(two) ->
  two;
f(_) ->
  other.
