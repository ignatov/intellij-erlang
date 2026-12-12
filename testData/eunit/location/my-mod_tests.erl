-module('my-mod_tests').
-include_lib("eunit/include/eunit.hrl").
a_test() -> ok.
gen_test_() -> [?_assertEqual(1, 2)].
