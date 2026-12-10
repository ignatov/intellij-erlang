test() ->
  try foo() of
    a -> 1;
    b -> 2
  catch
    _:_ -> 3
  after
    <caret>
  end