-export([nested_assign/1, deep_case/1, multi_clause_inner/1, multi_clause_outer/1,
         case_in_receive/1, receive_in_case/1, case_in_begin/1,
         used_in_later_case/1, used_in_later_fun/1, used_in_later_receive/1,
         sibling_outer_case/1, sibling_outer_receive/1, after_outer_receive/1,
         guard_outer_receive/1, sibling_outer_if/1, after_outer_if/1,
         partial_outer_if/1, multi_branch_outer_if/1,
         partial_outer_receive/1, partial_outer_receive_after/1,
         complete_outer_receive_after/1, multi_clause_receive_in_case/1,
         andalso_right_in_case/1, orelse_right_in_case/1, andalso_left_in_case/1,
         catch_in_case/1, sibling_tuple_element/1,
         fun_boundary/1, fun_in_case_boundary/1,
         fun_assign_in_case_boundary/1, lc_boundary/1, try_of_boundary/1,
         try_catch_boundary/1, try_protected_to_catch/1, try_protected_to_after/1,
         try_protected_after_try/1, try_protected_to_of/1,
         partial_outer_case/1, partial_inner_case/1]).

nested_assign(A) ->
  case A of _ -> case A of _ -> X = 1 end end,
  X.

deep_case(A) ->
  case A of _ -> case A of _ -> case A of X -> ok end end end,
  X.

multi_clause_inner(A) ->
  case A of _ -> case A of {ok, X} -> ok; {error, X} -> ok end end,
  X.

multi_clause_outer(A) ->
  case A of 1 -> case A of X -> ok end; 2 -> X = 2 end,
  X.

case_in_receive(A) ->
  receive _ -> case A of X -> ok end end,
  X.

receive_in_case(A) ->
  case A of _ -> receive X -> ok end end,
  X.

case_in_begin(A) ->
  case A of _ -> begin case A of X -> ok end end end,
  X.

used_in_later_case(A) ->
  case A of _ -> case A of X -> ok end end,
  case A of _ -> X end.

used_in_later_fun(A) ->
  case A of _ -> case A of X -> ok end end,
  fun() -> X end.

used_in_later_receive(A) ->
  case A of _ -> case A of X -> ok end end,
  receive _ -> X end.

sibling_outer_case(A) ->
  case A of
    1 -> case A of <warning descr="Unused variable 'X'">X</warning> -> ok end;
    2 -> <error descr="Variable 'X' is unbound">X</error>
  end.

sibling_outer_receive(A) ->
  receive
    1 -> case A of <warning descr="Unused variable 'X'">X</warning> -> ok end;
    2 -> <error descr="Variable 'X' is unbound">X</error>
  end.

after_outer_receive(A) ->
  receive
    1 -> case A of <warning descr="Unused variable 'X'">X</warning> -> ok end
  after 0 ->
    <error descr="Variable 'X' is unbound">X</error>
  end.

guard_outer_receive(A) ->
  receive
    _ -> case A of _ -> <warning descr="Unused variable 'X'">X</warning> = 1 end;
    _ when <error descr="Variable 'X' is unbound">X</error> == 1 -> ok
  end.

fun_boundary(A) ->
  fun() -> case A of <warning descr="Unused variable 'X'">X</warning> -> ok end end,
  <error descr="Variable 'X' is unbound">X</error>.

fun_in_case_boundary(A) ->
  case A of _ -> fun() -> case A of <warning descr="Unused variable 'X'">X</warning> -> ok end end end,
  <error descr="Variable 'X' is unbound">X</error>.

fun_assign_in_case_boundary(A) ->
  case A of _ -> fun() -> <warning descr="Unused variable 'X'">X</warning> = 1 end end,
  <error descr="Variable 'X' is unbound">X</error>.

lc_boundary(A) ->
  [case A of X -> X end || _ <- [1]],
  <error descr="Variable 'X' is unbound">X</error>.

try_of_boundary(A) ->
  try A of
    _ -> case A of <warning descr="Unused variable 'X'">X</warning> -> ok end
  catch
    _:_ -> ok
  end,
  <error descr="Variable 'X' is unbound">X</error>.

try_catch_boundary(A) ->
  try A
  catch
    _:_ -> case A of <warning descr="Unused variable 'X'">X</warning> -> ok end
  end,
  <error descr="Variable 'X' is unbound">X</error>.

sibling_outer_if(A) ->
  if
    A -> case A of <warning descr="Unused variable 'X'">X</warning> -> ok end;
    true -> <error descr="Variable 'X' is unbound">X</error>
  end.

after_outer_if(A) ->
  if
    A -> case A of X -> ok end
  end,
  X.

try_protected_to_catch(A) ->
  try case A of <warning descr="Unused variable 'X'">X</warning> -> ok end
  catch
    _:_ -> <error descr="Variable 'X' is unbound">X</error>
  end.

try_protected_to_after(A) ->
  try case A of <warning descr="Unused variable 'X'">X</warning> -> ok end
  after
    <error descr="Variable 'X' is unbound">X</error>
  end.

try_protected_after_try(A) ->
  try case A of <warning descr="Unused variable 'X'">X</warning> -> ok end
  catch
    _:_ -> ok
  end,
  <error descr="Variable 'X' is unbound">X</error>.

try_protected_to_of(A) ->
  try case A of X -> ok end of
    _ -> X
  catch
    _:_ -> ok
  end.

partial_outer_case(A) ->
  case A of
    a -> case A of <warning descr="Unused variable 'X'">X</warning> -> ok end;
    _ -> ok
  end,
  <error descr="Variable 'X' is unbound">X</error>.

partial_inner_case(A) ->
  case A of
    a -> case A of 1 -> <warning descr="Unused variable 'X'">X</warning> = 1; _ -> ok end;
    _ -> <warning descr="Unused variable 'X'">X</warning> = 2
  end,
  <error descr="Variable 'X' is unbound">X</error>.

partial_outer_if(A) ->
  if
    A -> case A of <warning descr="Unused variable 'X'">X</warning> -> ok end;
    true -> ok
  end,
  <error descr="Variable 'X' is unbound">X</error>.

multi_branch_outer_if(A) ->
  if
    A -> case A of X -> ok end;
    true -> case A of X -> ok end
  end,
  X.

partial_outer_receive(A) ->
  receive
    a -> case A of <warning descr="Unused variable 'X'">X</warning> -> ok end;
    b -> ok
  end,
  <error descr="Variable 'X' is unbound">X</error>.

partial_outer_receive_after(A) ->
  receive
    a -> case A of <warning descr="Unused variable 'X'">X</warning> -> ok end
  after 0 ->
    ok
  end,
  <error descr="Variable 'X' is unbound">X</error>.

complete_outer_receive_after(A) ->
  receive
    a -> case A of X -> ok end
  after 0 ->
    X = 1
  end,
  X.

multi_clause_receive_in_case(A) ->
  case A of _ -> receive {a, X} -> ok; {b, X} -> ok end end,
  X.

andalso_right_in_case(A) ->
  case A of _ -> A andalso case A of <warning descr="Unused variable 'X'">X</warning> -> ok end end,
  <error descr="Variable 'X' is unbound">X</error>.

orelse_right_in_case(A) ->
  case A of _ -> A orelse case A of <warning descr="Unused variable 'X'">X</warning> -> ok end end,
  <error descr="Variable 'X' is unbound">X</error>.

andalso_left_in_case(A) ->
  case A of _ -> (case A of X -> true end) andalso X end,
  X.

catch_in_case(A) ->
  case A of _ -> catch case A of <warning descr="Unused variable 'X'">X</warning> -> ok end end,
  <error descr="Variable 'X' is unbound">X</error>.

sibling_tuple_element(A) ->
  {case A of _ -> case A of <warning descr="Unused variable 'X'">X</warning> -> ok end end, <error descr="Variable 'X' is unbound">X</error>}.
