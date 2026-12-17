-define(BODY, -> ok).

foo() ->
  try
    begin<caret> catch badarg ?BODY end.