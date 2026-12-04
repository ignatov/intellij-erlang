-module(exportedOnlyInUndefinedIfdef).

-ifdef(NOT_DEFINED).
-export_type([t/0]).
-endif.

-type t<caret>() :: atom().
