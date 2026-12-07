-export([f/1]).
-if(?OTP_RELEASE < 21).
-compile(no_auto_import).
-endif.

f(X) when abs(X) > 0 -> ok.
