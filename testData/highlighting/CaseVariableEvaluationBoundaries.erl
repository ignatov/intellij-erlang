-module('CaseVariableEvaluationBoundaries').
-export([
  andalso_rhs_not_exported/1,
  orelse_rhs_not_exported/1,
  andalso_lhs_exported/1,
  andalso_lhs_to_rhs/1,
  andalso_rhs_same_rhs/1,
  catch_not_exported/1,
  catch_same_body/1,
  try_not_exported/1,
  try_body_to_of/1,
  try_body_not_in_catch/1,
  tuple_sibling_not_exported/1,
  list_sibling_not_exported/1,
  tuple_exported_after_comma/1,
  case_head_to_clause/1,
  match_rhs_to_lhs/1,
  case_branch_catch_not_guaranteed/1,
  receive_timeout_exported/1,
  case_branch_nested_receive/1,
  case_branch_nested_receive_partial/1,
  case_branch_nested_if/1,
  case_branch_nested_if_partial/1,
  case_branch_andalso_rhs_not_guaranteed/1,
  case_branch_andalso_lhs_guaranteed/1,
  case_branch_try_not_guaranteed/1
]).

andalso_rhs_not_exported(A) ->
  A andalso (case A of X -> X end),
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.

orelse_rhs_not_exported(A) ->
  A orelse (case A of X -> X end),
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.

andalso_lhs_exported(A) ->
  (case A of X -> X end) andalso A,
  fun() -> X end.

andalso_lhs_to_rhs(A) ->
  (case A of X -> X end) andalso (fun() -> X end)().

andalso_rhs_same_rhs(A) ->
  A andalso begin case A of X -> X end, fun() -> X end end.

catch_not_exported(A) ->
  catch (case A of X -> X end),
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.

catch_same_body(A) ->
  catch begin case A of X -> X end, fun() -> X end end.

try_not_exported(A) ->
  try case A of X -> X end catch _:_ -> ok end,
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.

try_body_to_of(A) ->
  try case A of X -> X end of _ -> fun() -> X end catch _:_ -> ok end.

try_body_not_in_catch(A) ->
  try case A of X -> X end catch _:_ -> fun() -> <error descr="Variable 'X' is unbound">X</error> end end.

tuple_sibling_not_exported(A) ->
  {case A of X -> X end, fun() -> <error descr="Variable 'X' is unbound">X</error> end}.

list_sibling_not_exported(A) ->
  [case A of X -> X end, fun() -> <error descr="Variable 'X' is unbound">X</error> end].

tuple_exported_after_comma(A) ->
  {case A of X -> X end, A},
  fun() -> X end.

case_head_to_clause(A) ->
  case (case A of X -> X end) of _ -> fun() -> X end end.

match_rhs_to_lhs(A) ->
  X = case A of X -> X end,
  fun() -> X end.

case_branch_catch_not_guaranteed(A) ->
  case A of
    ok -> <warning descr="Unused variable 'X'">X</warning> = 1;
    _ -> catch (<warning descr="Unused variable 'X'">X</warning> = 2)
  end,
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.

receive_timeout_exported(A) ->
  receive ok -> ok after (case A of X -> X end) -> ok end,
  fun() -> X end.

case_branch_nested_receive(A) ->
  case A of
    ok -> X = 1;
    _ -> receive X -> X after 0 -> X = 2 end
  end,
  fun() -> X end.

case_branch_nested_receive_partial(A) ->
  case A of
    ok -> X = 1;
    _ -> receive X -> X after 0 -> ok end
  end,
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.

case_branch_nested_if(A) ->
  case A of
    ok -> X = 1;
    _ -> if A -> X = 2; true -> <warning descr="Unused variable 'X'">X</warning> = 3 end
  end,
  fun() -> X end.

case_branch_nested_if_partial(A) ->
  case A of
    ok -> <warning descr="Unused variable 'X'">X</warning> = 1;
    _ -> if A -> <warning descr="Unused variable 'X'">X</warning> = 2; true -> ok end
  end,
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.

case_branch_andalso_rhs_not_guaranteed(A) ->
  case A of
    ok -> <warning descr="Unused variable 'X'">X</warning> = 1;
    _ -> A andalso (<warning descr="Unused variable 'X'">X</warning> = 2)
  end,
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.

case_branch_andalso_lhs_guaranteed(A) ->
  case A of
    ok -> X = 1;
    _ -> (X = 2) andalso A
  end,
  fun() -> X end.

case_branch_try_not_guaranteed(A) ->
  case A of
    ok -> <warning descr="Unused variable 'X'">X</warning> = 1;
    _ -> try <warning descr="Unused variable 'X'">X</warning> = 2 catch _:_ -> ok end
  end,
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.
