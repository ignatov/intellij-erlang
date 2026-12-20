-define(LIMIT, 10).
-spec foo(N :: integer(), F :: float(), Mode :: atom(), C :: char(), M :: integer(), Rev :: integer(), B :: any()) -> atom().
foo(N = 0, F = 1.5, Mode = read, C = $a, M = ?LIMIT, 0 = Rev, A = B) -> ok.
