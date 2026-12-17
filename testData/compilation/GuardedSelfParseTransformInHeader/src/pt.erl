-module(pt).
-define(IS_PT, true).
-include("h.hrl").
-export([parse_transform/2]).

parse_transform(Forms, _Options) -> Forms.
