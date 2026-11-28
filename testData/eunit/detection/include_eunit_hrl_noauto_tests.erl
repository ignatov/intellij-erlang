-module(include_eunit_hrl_noauto_tests).

-define(EUNIT_NOAUTO, true).
-include("eunit.hrl").

foo_test() ->
  ?assert(true).
