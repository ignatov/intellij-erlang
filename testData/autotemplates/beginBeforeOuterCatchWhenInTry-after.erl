foo() ->
  try
    begin
      <caret>
    end catch E when E == 1 -> ok end.