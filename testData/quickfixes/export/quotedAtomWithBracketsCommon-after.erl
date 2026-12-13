-module(quotedAtomWithBracketsCommon).

-export(['f[x'/0, foo/0]).

'f[x'() -> ok.
fo<caret>o() -> ok.
