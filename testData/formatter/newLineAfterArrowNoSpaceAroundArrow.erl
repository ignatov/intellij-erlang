-module(newLineAfterArrowNoSpaceAroundArrow).
-export([f/1]).

f(1) -> one;
f(_) -> two,
  other.
