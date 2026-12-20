-module('SpecAnonymousTypeVariable').
-export([f/1, g/1, ok1/1, ok2/1, ok3/1, ok4/1]).

-spec f(X) -> X when <error>_</error> :: atom().
f(X) -> X.

-spec g(X) -> X when is_subtype(<error>_</error>, atom()).
g(X) -> X.

-callback cb1(X) -> X when <error>_</error> :: atom().
-callback cb2(X) -> X when is_subtype(<error>_</error>, atom()).

-spec ok1(_ :: atom()) -> ok.
ok1(_) -> ok.

-spec ok2(X) -> X when _X :: atom().
ok2(X) -> X.

-spec ok3(X) -> X when X :: _.
ok3(X) -> X.

-spec ok4(X) -> X when is_subtype(X, _).
ok4(X) -> X.
