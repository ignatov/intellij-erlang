foo() ->
  try
    maybe
      <caret>catch bar()
  catch _:_ -> ok end.