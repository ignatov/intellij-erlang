-module(quotedAtomWithBracketsCommon).

-export_type(['a[b'/0]).

-type 'a[b'() :: atom().
-type fo<caret>o() :: atom().
