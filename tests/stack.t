# Stack words and arithmetic.  .S prints bottom to top.

> 1 2 3 .s
1 2 3 .s 0001 0002 0003  ok

> . . . .s
. . . .s 0003 0002 0001  ok

> 1 2 3 rot . . .
1 2 3 rot . . . 0001 0003 0002  ok

> 1 2 over . . .
1 2 over . . . 0001 0002 0001  ok

> 1 2 swap . .
1 2 swap . . 0001 0002  ok

> 5 dup . .
5 dup . . 0005 0005  ok

> 1 2 drop .
1 2 drop . 0001  ok

> 7 1+ . 7 1- . 7 2* .
7 1+ . 7 1- . 7 2* . 0008 0006 000e  ok

# 16-bit wraparound.
> ff . ffff 1 + . 0 1 - .
ff . ffff 1 + . 0 1 - . 00ff 0000 ffff
ok
