-export([a/0]).

a() -> ?BEAM(fun <error descr="A fun with a variable function name needs a module: fun M:F/Arity">X</error>/1).
