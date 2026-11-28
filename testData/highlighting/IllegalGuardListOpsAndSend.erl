-module('IllegalGuardListOpsAndSend').
-export([append/1, subtract/1, send/1, plus/1, quoted/1, allowed/1, args/1, in_case/1, in_if/1]).

append(L) when erlang:<error descr="Illegal guard expression">'++'(L, L)</error> =:= [] -> L.
subtract(L) when erlang:<error descr="Illegal guard expression">'--'(L, L)</error> =:= [] -> L.
send(L) when erlang:<error descr="Illegal guard expression">'!'(L, L)</error> =:= [] -> L.
plus(L) when erlang:'+'(L, L) =:= 0 -> L.
quoted(L) when 'erlang':<error descr="Illegal guard expression">'++'(L, L)</error> =:= [] -> L.
allowed(L) when erlang:'div'(L, 2) =:= erlang:'bnot'(L), erlang:'and'(erlang:'<'(L, 1), erlang:'=/='(L, 0)) -> L.
args(L) when erlang:'+'(<error descr="Call to local/imported function zoo/1 is illegal in guard">zoo(L)</error>, 1) =:= 0 -> L.
in_case(L) -> case L of X when erlang:<error descr="Illegal guard expression">'--'(X, X)</error> =:= [] -> X end.
in_if(L) -> if erlang:<error descr="Illegal guard expression">'!'(L, L)</error> =:= L -> L; true -> L end.
zoo(L) -> L.
