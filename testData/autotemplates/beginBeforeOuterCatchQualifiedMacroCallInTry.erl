-define(HANDLE(X), X -> ok).

foo() ->
  try
    begin<caret> catch error:?HANDLE(badarg) end.