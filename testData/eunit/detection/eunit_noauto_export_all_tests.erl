-module(eunit_noauto_export_all_tests).

-define(EUNIT_NOAUTO, true).
-include_lib("eunit/include/eunit.hrl").

-compile(export_all).

foo_test() ->
  ?assert(true).
