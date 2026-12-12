-module(macroNamed).

-define(T, foo).

-export_type([?T/0]).

-type ?<caret>T() :: atom().
