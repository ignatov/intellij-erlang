-module('SpecAnonymousTypeVariable').
-export([f/1, g/1, h/1, i/1, j/1, k/1, l/1, ok1/1, ok2/1, ok3/1, ok4/1, ok5/1, ok6/1, ok7/1, ok8/1, ok9/1, ok10/1, ok11/1]).

-define(C, X :: atom()).
-define(V, X).
-define(BAD_MACRO, -spec m(X) -> X when _ :: atom()).

-spec f(X) -> X when <error descr="bad type variable">_</error> :: atom().
f(X) -> X.

-spec g(X) -> X when is_subtype(<error descr="bad type variable">_</error>, atom()).
g(X) -> X.

-spec h(X) -> X when 'is_subtype'(<error descr="bad type variable">_</error>, atom()).
h(X) -> X.

-spec i(X) -> X when is_subtype((<error descr="bad type variable">_</error>), atom()).
i(X) -> X.

-spec j(X) -> X when is_subtype(<error descr="bad type variable">_</error> :: atom(), atom()).
j(X) -> X.

-spec k(X) -> X when X :: atom(), <error descr="bad type variable">_</error> :: integer().
k(X) -> X.

-spec l(X) -> X when X :: atom();
       (Y) -> Y when <error descr="bad type variable">_</error> :: integer().
l(X) -> X.

-callback cb1(X) -> X when <error descr="bad type variable">_</error> :: atom().
-callback cb2(X) -> X when is_subtype(<error descr="bad type variable">_</error>, atom()).

-spec ok1(_ :: atom()) -> ok.
ok1(_) -> ok.

-spec ok2(X) -> X when _X :: atom().
ok2(X) -> X.

-spec ok3(X) -> X when X :: _.
ok3(X) -> X.

-spec ok4(X) -> X when is_subtype(X, _).
ok4(X) -> X.

-spec ok5(_) -> _.
ok5(X) -> X.

-spec ok6(X) -> X when X :: _ :: atom().
ok6(X) -> X.

-spec ok7(X) -> X when foo(_, atom()).
ok7(X) -> X.

-spec ok8(X) -> X when is_subtype(_, atom(), term()).
ok8(X) -> X.

-spec ok9(X) -> X when is_subtype(_).
ok9(X) -> X.

-spec ok10(X) -> X when ?C.
ok10(X) -> X.

-spec ok11(X) -> X when is_subtype(?V, atom()).
ok11(X) -> X.
