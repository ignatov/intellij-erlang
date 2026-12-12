-compile([{no_auto_import, [{abs, 1}]}]).
-export([f/1]).

f(X) when <error descr="Illegal guard expression">abs(X)</error> > 0 -> ok.
