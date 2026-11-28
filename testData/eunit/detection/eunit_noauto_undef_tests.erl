-module(eunit_noauto_undef_tests).

-define(EUNIT_NOAUTO, true).
-undef(EUNIT_NOAUTO).
-include_lib("eunit/include/eunit.hrl").

foo_test() ->
  ?assert(true).
