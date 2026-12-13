-module(queue).
-export([new/0]).
-export_type([queue/0, queue/1]).

-opaque queue(Item) :: {list(Item), list(Item)}.
-type queue() :: queue(_).

-spec new() -> queue(none()).
new() -> {[], []}.
