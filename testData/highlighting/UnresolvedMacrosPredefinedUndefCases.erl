-module('UnresolvedMacrosPredefinedUndefCases').
-export([f/0]).
-undef(MODULE).
-undef(MODULE_STRING).
-undef(FILE).
-undef(MACHINE).
-undef(OTP_RELEASE).
-undef(LINE).
-undef(FUNCTION_NAME).
-undef(FUNCTION_ARITY).
f() -> {<error descr="Unresolved macros '?MODULE'">?'MODULE'</error>, <error descr="Unresolved macros '?MODULE_STRING'">?MODULE_STRING</error>, <error descr="Unresolved macros '?FILE'">?FILE</error>, <error descr="Unresolved macros '?MACHINE'">?MACHINE</error>, <error descr="Unresolved macros '?OTP_RELEASE'">?OTP_RELEASE</error>,
        ?LINE, ?FUNCTION_NAME, ?FUNCTION_ARITY, <error descr="Unresolved macros '?'FUNCTION_NAME''">?'FUNCTION_NAME'</error>}.
