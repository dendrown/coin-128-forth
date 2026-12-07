# Colon definitions, single- and multi-line.

> : t 1 2 + . ;
: t 1 2 + . ;  ok

> t
t 0003  ok

# A definition spanning lines: no "ok" while compiling, but each line still
# ends with a CR (otherwise the editor re-reads the same line).
> : u
: u

> 5 .
5 .

> ;
;  ok

> u
u 0005  ok

> t u
t u 0003 0005  ok
