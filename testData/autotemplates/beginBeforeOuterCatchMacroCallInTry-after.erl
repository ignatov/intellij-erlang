-define(HANDLE(X), error:X -> ok).

foo() ->
  try
    begin
      <caret>
    end catch ?HANDLE(badarg) end.