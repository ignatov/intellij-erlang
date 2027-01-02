-module('UnusedCaseClauseVariableUsedInLaterClause').
-export([f/1]).
f(A) ->
    case A of
        {<warning descr="Unused variable 'Y'">Y</warning>} -> 1;
        [Y] -> Y
    end.
