f(A, B) -> A or B.
g(X, Y) -> is_atom(X) andalso is_list(Y).
h(A, B) -> A orelse B.
k(X, Y) when X<Y orelse (Y>1) -> X and Y or (X xor Y).
