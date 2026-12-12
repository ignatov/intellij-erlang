-module(qualifiedRecord).
-export([f/0]).

f() -> #nosuch:re<caret>c{a = 1}.
