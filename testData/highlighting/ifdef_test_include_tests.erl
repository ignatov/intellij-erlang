-module(ifdef_test_include_tests).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-ifdef(TEST).
foo_test() ->
  ?assert(true).
-endif.
