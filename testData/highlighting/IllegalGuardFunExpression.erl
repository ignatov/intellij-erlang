-export([f/1, g/1, h/1]).

f(X) when <error descr="Illegal guard expression">fun() -> ok end</error> =:= X -> ok.
g(X) when <error descr="Illegal guard expression">fun h/1</error> =:= X -> ok.
h(X) -> X.
