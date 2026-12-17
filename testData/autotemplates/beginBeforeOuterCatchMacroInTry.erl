-define(HANDLE, error:badarg -> ok).

foo() ->
  try
    begin<caret> catch ?HANDLE end.