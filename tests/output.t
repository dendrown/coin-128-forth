# Screen output edge cases.

# Output that crosses the end of a 40-column row must not lose characters
# (. once advanced the cursor by poking PNTR).
> 1 . 2 . 3 . 4 . 5 . 6 . 7 . 8 .
1 . 2 . 3 . 4 . 5 . 6 . 7 . 8 . 0001 000
2 0003 0004 0005 0006 0007 0008  ok

# An input line longer than one screen row is one logical line to BASIN.
> 1 2 3 4 5 6 7 8 9 a b c d e f + + + + + + + + + + + + + + .
1 2 3 4 5 6 7 8 9 a b c d e f + + + + +
+ + + + + + + + + . 0078  ok

> ascii a emit
ascii a emit a ok
