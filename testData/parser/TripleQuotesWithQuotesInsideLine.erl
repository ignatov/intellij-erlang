-module(t3).
-export([f/0, g/0, h/0]).
-doc """
Example: X = """ then text.
""".
f() ->
    """
    a """ b
    """.
g() ->
    """"
    a """" b
    """".
h() ->
    ~B"""
    x """ y
    """.
