-define(EXPR, bar()).

foo() ->
  try
    begin
      <caret>catch ?EXPR
  catch _:_ -> ok end.