-define(BODY, -> ok).

foo() ->
  try
    begin
      <caret>
    end catch badarg ?BODY end.