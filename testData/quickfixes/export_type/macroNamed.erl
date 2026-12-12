-module(macroNamed).

-define(T, foo).

-type ?<caret>T() :: atom().
