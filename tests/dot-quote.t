# ." in interpret mode prints straight from the TIB.

> ." hello"
." hello" hello ok

# Embedded blanks are printed; two strings on one line.
> ." a   b" ." c"
." a   b" ." c" a   bc ok

# Only the single delimiter after ." is skipped.
> ."   x"
."   x"   x ok

# Parsing resumes after the closing quote.
> ." hi" 5 .
." hi" 5 . hi0005  ok

# No closing quote: print to end of line.  The odd quote count used to leave
# the screen editor in quote mode (QTSW), drawing query's cursor-rights as
# reverse "]]" over the input.
> ." no end
." no end no end ok

> ."
."  ok

> 1 2 + .
1 2 + . 0003  ok
