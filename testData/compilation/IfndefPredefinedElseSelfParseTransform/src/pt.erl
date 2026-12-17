-module(pt).
-ifndef(OTP_RELEASE).
-else.
-compile({parse_transform, pt}).
-endif.
-export([parse_transform/2]).

parse_transform(Forms, _Options) -> Forms.
