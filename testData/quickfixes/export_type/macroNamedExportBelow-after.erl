-module(macroNamedExportBelow).

-export_type([u/0]).

-define(T, foo).

-export_type([v/0, ?T/0]).

-type ?<caret>T() :: atom().
-type u() :: atom().
-type v() :: atom().
