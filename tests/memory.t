# Fetch and store, using HERE as a scratch cell.

> 5 here ! here @ .
5 here ! here @ . 0005  ok

> 1234 here ! here @ .
1234 here ! here @ . 1234  ok

> 41 here c! here c@ .
41 here c! here c@ . 0041  ok

# c! writes only the low byte.
> 0 here ! 1234 here c! here @ .
0 here ! 1234 here c! here @ . 0034  ok
