-module('FunctionStubsRoundTrip').
-export([f/0, 'quoted-name'/1]).

f() -> ok.

'quoted-name'(X) -> X.

g(A, B) -> {A, B}.
