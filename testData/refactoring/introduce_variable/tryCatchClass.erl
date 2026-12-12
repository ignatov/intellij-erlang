f() ->
  try g(1)
  catch
    <selection>throw</selection>:ok -> g(throw)
  end.
