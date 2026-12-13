-module(erl_id_trans).
-moduledoc """
An identity parse transform.
""".
-export([parse_transform/2]).

parse_transform(Forms, _Options) -> Forms.
