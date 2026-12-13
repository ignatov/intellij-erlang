-export([bad/1]).

bad(<error>?BEAM ++ Rest</error>) -> Rest;
bad(<error>[?BEAM] ++ Rest</error>) -> Rest.
