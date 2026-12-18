-export([later_clauses/1, case_body_var/1, receive_var/1, nested_case/1, multi_clause_case/1,
         rematch_later/1, case_in_fun/1, shadow_fun/1, shadow_lc/1,
         no_leak_sibling_nested_case/1, no_leak_sibling_fun/1, no_leak_outer_sibling/1,
         no_leak_case_head/0, no_leak_receive_after/0, no_leak_lc/1, no_leak_fun/1]).

later_clauses(A) ->
  case A of X -> ok end,
  if A > 0 -> X; true -> X end,
  receive _ -> X end,
  try X catch _:_ -> X end,
  [X + Y || Y <- [1]].

case_body_var(A) ->
  case A of _ -> X = 1 end,
  case A of _ -> X end,
  fun() -> X end.

receive_var(A) ->
  receive X -> ok end,
  case A of _ -> X end,
  fun() -> X end.

nested_case(A) ->
  case A of
    _ ->
      case A of
        X -> ok
      end
  end,
  fun() -> X end.

multi_clause_case(A) ->
  case A of
    {ok, X} -> ok;
    {error, X} -> ok
  end,
  fun() -> X end.

rematch_later(A) ->
  case A of X -> ok end,
  case A of _ -> X = 1 end,
  case A of X -> ok end,
  if A > 0 -> X = 2; true -> ok end,
  receive _ -> X = 3 end,
  fun() -> X = 4 end.

case_in_fun(A) ->
  fun() ->
    case A of X -> ok end,
    fun() -> X end
  end.

shadow_fun(A) ->
  case A of <warning descr="Unused variable 'X'">X</warning> -> ok end,
  fun(X) -> X end.

shadow_lc(A) ->
  case A of <warning descr="Unused variable 'X'">X</warning> -> ok end,
  [X || X <- [1]].

no_leak_sibling_nested_case(A) ->
  case A of
    X -> X;
    _ -> case A of _ -> <error descr="Variable 'X' is unbound">X</error> end
  end.

no_leak_sibling_fun(A) ->
  case A of
    X -> X;
    _ -> fun() -> <error descr="Variable 'X' is unbound">X</error> end
  end.

no_leak_outer_sibling(A) ->
  case A of
    1 -> case A of X -> X end;
    2 -> fun() -> <error descr="Variable 'X' is unbound">X</error> end
  end.

no_leak_case_head() ->
  case <error descr="Variable 'X' is unbound">X</error> of X -> X end.

no_leak_receive_after() ->
  receive X -> X after 0 -> fun() -> <error descr="Variable 'X' is unbound">X</error> end end.

no_leak_lc(A) ->
  [case A of X -> X end || _ <- [1]],
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.

no_leak_fun(A) ->
  fun() -> case A of X -> X end end,
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.
