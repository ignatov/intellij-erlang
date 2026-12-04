-module(exportToUndefinedIfdef).

-ifdef(NOT_DEFINED).
-export_type([t/0]).
-endif.

-type t() :: atom().
-type u<caret>() :: atom().
