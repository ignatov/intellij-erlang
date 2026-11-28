-module(include_eunit_hrl_notest_tests).

-define(NOTEST, true).
-include("eunit.hrl").

foo_test() ->
  ?assert(true).
