-module('MaybeOuterVariableStillResolves').
-export([f/1, g/1, id/1]).
f(A) ->
    X = 1,
    id(maybe X ?= A, ok else _ -> X end),
    X.
g(A) ->
    maybe
        X ?= A,
        Y = X,
        maybe Z ?= Y, {X, Y, Z} end
    end.
id(A) -> A.
