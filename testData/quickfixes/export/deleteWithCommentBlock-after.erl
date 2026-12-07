-module(deleteWithCommentBlock).
-export([next/0]).

%%% Section header.

prev() -> ok. % about prev<caret>

next() -> prev().
