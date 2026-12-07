-module(deleteWithCommentBlock).
-export([next/0]).

%%% Section header.

prev() -> ok. % about prev
%% Old helper,
%% in two lines.
-spec old() -> ok.
% Between spec and function.
o<caret>ld() -> ok.

next() -> prev().
