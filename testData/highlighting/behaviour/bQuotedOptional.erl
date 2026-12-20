-module(bQuotedOptional).

-callback 'my-cb'(term()) -> ok.
-optional_callbacks(['my-cb'/1]).
