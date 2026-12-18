-export([if_sibling_case_to_fun/1, if_sibling_direct/1, if_all_branches_export/1,
         case_partial_to_fun/1, case_partial_direct/1, case_partial_nested_case/1,
         case_full_nested_case/1, case_partial_fun_binding/1,
         receive_partial/0, receive_after_partial/0, receive_after_only_partial/0,
         receive_after_all/0, if_partial/1]).

if_sibling_case_to_fun(A) ->
  if
    A -> case A of X -> X end;
    true -> fun() -> <error descr="Variable 'X' is unbound">X</error> end
  end.

if_sibling_direct(A) ->
  if
    A -> <warning descr="Unused variable 'X'">X</warning> = 1;
    true -> <error descr="Variable 'X' is unbound">X</error>
  end.

if_all_branches_export(A) ->
  if
    A -> case A of X -> X end;
    true -> X = 1
  end,
  fun() -> X end.

case_partial_to_fun(A) ->
  case A of
    {ok, X} -> X;
    error -> ok
  end,
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.

case_partial_direct(A) ->
  case A of
    {ok, X} -> X;
    error -> ok
  end,
  <error descr="Variable 'X' is unbound">X</error>.

case_partial_nested_case(A) ->
  case A of
    {ok, X} -> X;
    error ->
      case A of
        1 -> <warning descr="Unused variable 'X'">X</warning> = 1;
        2 -> ok
      end
  end,
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.

case_full_nested_case(A) ->
  case A of
    {ok, X} -> X;
    error ->
      case A of
        1 -> X = 1, X;
        2 -> X = 2, X
      end
  end,
  fun() -> X end.

case_partial_fun_binding(A) ->
  case A of
    {ok, X} -> X;
    error -> fun(X) -> X end
  end,
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.

receive_partial() ->
  receive
    {ok, X} -> X;
    error -> ok
  end,
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.

receive_after_partial() ->
  receive
    {ok, X} -> X
  after 0 ->
    ok
  end,
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.

receive_after_only_partial() ->
  receive
    {ok, Y} -> Y
  after 0 ->
    <warning descr="Unused variable 'X'">X</warning> = 1
  end,
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.

receive_after_all() ->
  receive
    {ok, X} -> X
  after 0 ->
    X = 1
  end,
  fun() -> X end.

if_partial(A) ->
  if
    A -> <warning descr="Unused variable 'X'">X</warning> = 1;
    true -> ok
  end,
  fun() -> <error descr="Variable 'X' is unbound">X</error> end.
