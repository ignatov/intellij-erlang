-compile(no_auto_import).
-export([h/1, k/2]).
-record(r, {a}).

h(X) when is_record(X, r) -> ok.
k(X, R) when <error descr="Illegal guard expression">is_record(X, R)</error> -> ok.
