-compile({no_auto_import, [abs/1, max/2]}).
-include("IllegalGuardNoAutoImportHeaderImport.hrl").
-export([f/1, h/2]).

f(X) when abs(X) > 0 -> ok.
h(L, B) -> <<X:(max(L, 1))>> = B, X.
