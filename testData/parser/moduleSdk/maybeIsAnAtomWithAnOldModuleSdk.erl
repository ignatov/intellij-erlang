-module(maybeIsAnAtomWithAnOldModuleSdk).
-export([f/1]).
-type maybe(T) :: T | undefined.
-export_type([maybe/1]).
f(maybe) -> ok.
