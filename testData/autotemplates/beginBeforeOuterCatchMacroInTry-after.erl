-define(HANDLE, error:badarg -> ok).

foo() ->
  try
    begin
      <caret>
    end catch ?HANDLE end.