-module(macroNamedExportAbove).

-export_type([u/0]).

-define(T, foo).

-type ?<caret>T() :: atom().
-type u() :: atom().
