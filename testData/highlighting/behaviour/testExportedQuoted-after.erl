-module(testExportedQuoted).

-behaviour(bQuoted).

-export(['my-cb'/1]).

'my-cb'(_) -> ok.
