-module(eunit_notest_with_test_tests).

-define(TEST, true).
-define(NOTEST, true).
-include_lib("eunit/include/eunit.hrl").

foo_test() ->
  ?assert(true).
