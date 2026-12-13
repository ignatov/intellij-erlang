-module(m).

-export_type([foo/0]).

%% A type.
-type fo<caret>o() :: atom().
