foo() ->
  try
    begin
      <caret>catch bar()
  catch _:_ -> ok end.