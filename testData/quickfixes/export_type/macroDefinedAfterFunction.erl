-module(macroDefinedAfterFunction).

f() -> ok.

-define(T, foo).

-type ?<caret>T() :: atom().
