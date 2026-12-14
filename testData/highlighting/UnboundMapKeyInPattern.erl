-module('UnboundMapKeyInPattern').
-export([
  gen_bound_outer/2, gen_bound_earlier/2, gen_computed/1, gen_nested/1, gen_map_as_key/1, gen_map_generator/1,
  gen_same_pattern_unused/1,
  fn_unbound/1, fn_same_head/2, fn_alias/2, fn_key_not_bound/1,
  fun_unbound/0, fun_same_head/0,
  case_unbound/1, case_same_pattern/1, case_same_pattern_unused/1, case_bound/2,
  match_unbound/1, match_same_pattern/1, match_same_pattern_unused/1, match_bound/2,
  upd_fun/1, upd_lc/1, upd_match/1
]).

gen_bound_outer(K, L) -> [V || #{K := V} <- L].
gen_bound_earlier(Ks, L) -> [V || K <- Ks, #{K := V} <- L].
gen_computed(L) -> [V || #{(<error descr="Variable 'K' is unbound">K</error> + 1) := V} <- L].
gen_nested(L) -> [V || #{<error descr="Variable 'K1' is unbound">K1</error> := #{<error descr="Variable 'K2' is unbound">K2</error> := V}} <- L].
gen_map_as_key(L) -> [V || #{#{<error descr="Variable 'K' is unbound">K</error> => 1} := V} <- L].
gen_map_generator(M) -> [K || K := _ <- M].
gen_same_pattern_unused(L) -> [V || {<warning descr="Unused variable 'K'">K</warning>, #{<error descr="Variable 'K' is unbound">K</error> := V}} <- L].

fn_unbound(#{<error descr="Variable 'K' is unbound">K</error> := V}) -> V.
fn_same_head(K, #{<error descr="Variable 'K' is unbound">K</error> := V}) -> V.
fn_alias(K, #{<error descr="Variable 'K' is unbound">K</error> := V} = X) -> {X, V}.
fn_key_not_bound(#{<error descr="Variable 'K' is unbound">K</error> := _}) -> <error descr="Variable 'K' is unbound">K</error>.

fun_unbound() -> fun(#{<error descr="Variable 'K' is unbound">K</error> := V}) -> V end.
fun_same_head() -> fun(<warning descr="Unused variable 'K'">K</warning>, #{<error descr="Variable 'K' is unbound">K</error> := V}) -> V end.

case_unbound(M) -> case M of #{<error descr="Variable 'K' is unbound">K</error> := V} -> V end.
case_same_pattern(X) -> case X of {K, #{<error descr="Variable 'K' is unbound">K</error> := V}} -> {K, V} end.
case_same_pattern_unused(X) -> case X of {K, #{<error descr="Variable 'K' is unbound">K</error> := V}} -> V end.
case_bound(K, M) -> case M of #{K := V} -> V end.

match_unbound(M) -> #{<error descr="Variable 'K' is unbound">K</error> := V} = M, V.
match_same_pattern(M) -> {K, #{<error descr="Variable 'K' is unbound">K</error> := V}} = M, {K, V}.
match_same_pattern_unused(M) -> {K, #{<error descr="Variable 'K' is unbound">K</error> := V}} = M, V.
match_bound(K, M) -> #{K := V} = M, V.

upd_fun(M) -> M#{fun(X) -> X end := 1}.
upd_lc(M) -> M#{[X || X <- [1]] := 1}.
upd_match(M) -> _ = M#{(X = 1) := 2}, X.
