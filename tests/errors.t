# Error recovery (Bug 2).  EXPECTED TO FAIL until the shared error path
# exists.  These expectations were written by hand, not recorded:
#   - the message follows the input after the usual one-column gap,
#     with no "ok";
#   - the rest of the line is discarded, and the stacks are reset;
#   - STATE returns to interpreting;
#   - the next line works normally.
# If you settle on a different message, re-record with --record and
# check the diff.

> xyzzy
xyzzy error!

> 1 2 + .
1 2 + . 0003  ok

# Error mid-line: "2 ." never runs, and the 1 pushed before the error
# is gone (the stack is reset).
> 1 xyzzy 2 .
1 xyzzy 2 . error!

> .s
.s  ok

# Repeated errors must not leak return-stack entries.
> xyzzy
xyzzy error!

> xyzzy
xyzzy error!

> xyzzy
xyzzy error!

> 1 2 + .
1 2 + . 0003  ok

# An error inside a colon definition returns to interpret state, so the
# next line gets its "ok" again.
> : bad xyzzy ;
: bad xyzzy ; error!

> 1 2 + .
1 2 + . 0003  ok

# A word longer than MAXWORD (12) takes the error path in WORD.
> abcdefghijklmnop
abcdefghijklmnop error!

> 1 2 + .
1 2 + . 0003  ok

# ---------------------------------------------------------------------------
# ?STACK: checked by INTERPRET after each word, so a word that underflows
# has already run.  "." prints whatever is below the stack, then the error.
# Store a known value there first so the "garbage" is predictable.
> 1234 1300 !
1234 1300 !  ok

> .
. 1234 stack underflow!

# Known blind spot: "+" on a one-item stack (X=$FE) reads and WRITES the
# second cell at PSTACK+2,X = $1400/$1401, just ABOVE the stack page, then
# leaves X=$00, the same as a legitimate "1 drop".  An after-the-fact check
# can't tell them apart (fig-Forth's ?STACK has the same hole).  The sum
# 0001 + (whatever was at $1400) lands at $1400.
> 0 1400 !
0 1400 !  ok

> 1 +
1 +  ok

> .s
.s  ok

> 1400 @ .
1400 @ . 0001  ok

# A colon word can go several cells under before control returns to the
# check; it still lands in the underflow band.
> : oops drop drop drop drop drop ;
: oops drop drop drop drop drop ;  ok

> oops
oops stack underflow!

> 1 2 + .
1 2 + . 0003  ok

# 64 cells is exactly full and fine; one more is overflow, and the stack
# is reset.
> 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
1 1 1 1  ok

> 1
1 stack overflow!

> .s
.s  ok

# Overflow partway through a line: the rest of the line is discarded.
> 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 2 .
1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
1 1 1 1 1 2 . stack overflow!

> .s
.s  ok

> 1 2 + .
1 2 + . 0003  ok
