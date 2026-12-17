-export([outer_var/1, same_clause/0, class_and_reason/0, leak_to_next_clause/0,
         leak_to_after/0, leak_after_try/0, case_in_catch/0, try_in_case/1,
         try_of_clauses/0, try_of_in_case/1]).

outer_var(R) ->
  try ok
  catch
    error:R -> ok;
    throw:R -> R
  end.

same_clause() ->
  try ok
  catch
    error:{R, R} when R =/= ok -> R
  end.

class_and_reason() ->
  try ok
  catch
    C:R = {_, _} -> {C, R};
    <warning descr="Unused variable 'C'">C</warning>:<warning descr="Unused variable 'R'">R</warning> -> ok
  end.

leak_to_next_clause() ->
  try ok
  catch
    error:R -> R;
    throw:_ -> <error descr="Variable 'R' is unbound">R</error>
  end.

leak_to_after() ->
  try ok
  catch
    error:R -> R
  after
    <error descr="Variable 'R' is unbound">R</error>
  end.

leak_after_try() ->
  try ok
  catch
    error:R -> R
  end,
  <error descr="Variable 'R' is unbound">R</error>.

case_in_catch() ->
  try ok
  catch
    error:R ->
      case R of
        1 -> X = 1;
        _ -> X = 2
      end,
      X;
    throw:_ ->
      <error descr="Variable 'X' is unbound">X</error>
  end.

try_in_case(A) ->
  case A of
    1 ->
      try ok
      catch
        error:R -> R;
        throw:<warning descr="Unused variable 'R'">R</warning> -> ok
      end;
    2 ->
      try ok
      catch
        error:R -> R
      end
  end.

try_of_clauses() ->
  try X = 1 of
    Y -> X + Y;
    <warning descr="Unused variable 'Y'">Y</warning> -> X
  catch
    _:_ -> ok
  end.

try_of_in_case(A) ->
  case A of
    1 ->
      try X = 1 of
        Y -> X + Y;
        <warning descr="Unused variable 'Y'">Y</warning> -> X
      catch
        _:_ -> ok
      end;
    2 ->
      ok
  end.
