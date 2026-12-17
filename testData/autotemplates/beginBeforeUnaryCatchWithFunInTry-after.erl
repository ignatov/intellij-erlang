foo() ->
  try
    begin
      <caret>catch fun() -> ok end
  catch _:_ -> ok end.