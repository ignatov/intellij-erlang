-module('IllegalGuardImportedFromInclude').
-include("IllegalGuardImportedFromInclude.hrl").
-export([f/1]).

f(X) when <error descr="Call to local/imported function member/2 is illegal in guard">member(X, [1])</error> -> ok.
