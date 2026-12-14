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
