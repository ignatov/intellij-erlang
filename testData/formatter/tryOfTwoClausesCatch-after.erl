test() ->
  try foo() of
    a -> 1;
    b -> 2
  catch
    <caret>
  end