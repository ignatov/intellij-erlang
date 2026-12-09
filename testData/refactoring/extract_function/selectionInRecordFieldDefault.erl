-module(selectionInRecordFieldDefault).

-record(r, {a = <selection>g(1)</selection>}).

g(X) -> X.
