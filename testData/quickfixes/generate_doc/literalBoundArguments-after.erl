-define(LIMIT, 10).
%% @doc Text
%% @param N Describe N
%% @param F Describe F
%% @param Mode Describe Mode
%% @param C Describe C
%% @param M Describe M
%% @returns What
<caret>foo(N = 0, F = 1.5, Mode = read, C = $a, M = ?LIMIT) -> {N, F, Mode, C, M}.
