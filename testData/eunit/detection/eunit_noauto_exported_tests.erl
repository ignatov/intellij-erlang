-module(eunit_noauto_exported_tests).

-define(EUNIT_NOAUTO, true).
-include_lib("eunit/include/eunit.hrl").

-export([foo_test/0]).

foo_test() ->
  ?assert(true).
