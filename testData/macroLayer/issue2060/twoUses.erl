-module(twoUses).
-export([f/0]).

-define(match(ExpectedRes, Expr),
        fun() ->
                AcTuAlReS = (catch (Expr)),
                case AcTuAlReS of
                    ExpectedRes -> {success, AcTuAlReS};
                    _ -> {fail, AcTuAlReS}
                end
        end()).

f() ->
    ?match(I when is_integer(I), length([])),
    ?match(I when is_integer(I), length([a])).
