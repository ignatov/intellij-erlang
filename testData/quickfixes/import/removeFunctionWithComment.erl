-import(incl, [crc32/1]).
-export([foo/0]).

%% Old crc32.
crc32<caret>(Data) -> Data.

foo() -> ok.
