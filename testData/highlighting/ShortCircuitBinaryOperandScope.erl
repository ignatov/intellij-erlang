-export([f/1, g/1]).

f(A) -> (Y = A) andalso Y.

g(A) -> (Y = A) orelse Y.
