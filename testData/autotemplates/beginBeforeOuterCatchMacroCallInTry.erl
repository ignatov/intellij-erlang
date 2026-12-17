-define(HANDLE(X), error:X -> ok).

foo() ->
  try
    begin<caret> catch ?HANDLE(badarg) end.