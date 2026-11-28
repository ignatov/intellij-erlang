-module(notest_explicit_autoexport_tests).

-define(NOTEST, true).
-include_lib("eunit/include/eunit.hrl").
-compile({parse_transform, eunit_autoexport}).

foo_test() ->
  ?assert(true).
