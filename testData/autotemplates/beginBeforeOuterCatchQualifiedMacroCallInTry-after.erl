-define(HANDLE(X), X -> ok).

foo() ->
  try
    begin
      <caret>
    end catch error:?HANDLE(badarg) end.