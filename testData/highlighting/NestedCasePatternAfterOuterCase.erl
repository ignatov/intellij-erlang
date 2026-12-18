-export([f/1]).

f(A) -> case A of _ -> case A of X -> ok end end, X.
