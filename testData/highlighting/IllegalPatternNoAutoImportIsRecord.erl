-compile({no_auto_import, [is_record/2]}).
-export([h/2, k/2]).
-record(r, {a}).

h(X, M) -> #{is_record(X, r) := V} = M, V.
k(X, B) -> <<Y:(is_record(X, r))>> = B, Y.
