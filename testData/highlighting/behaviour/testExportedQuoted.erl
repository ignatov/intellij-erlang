-module(testExportedQuoted).

-behaviour(bQuoted<caret>).

'my-cb'(_) -> ok.
