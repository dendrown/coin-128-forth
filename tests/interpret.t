# Outer interpreter: numbers, arithmetic, EMIT, line handling.
# Numbers are hex; "." prints four digits.

> 1 2 + .
1 2 + . 0003  ok

> 41 emit 42 emit
41 emit 42 emit ab ok

# Several words on one line (interpret loops via BRANCH until the NUL word).
> 1 2 3 + + .
1 2 3 + + . 0006  ok

# Empty line and blank-only line: just "ok".
>
   ok

>    
   ok

# Trailing and leading blanks around words.
>   5 .   
  5 . 0005  ok

> 9 dup + .
9 dup + . 0012  ok

> 7 3 - .
7 3 - . 0004  ok

> 1 2 swap . .
1 2 swap . . 0001 0002  ok
