list >> remove
| [X . T] X T |.
| [H . T] X [H . R] |
dif H X,
remove T X R.

list >> duplicates
| Xs Dups |
findall C Dups {
  list_member Xs C,
  value C V,
  remove Xs C Rest,
  list_member Rest D,
  value D V
}.
| Xs Dups |
group_by_value Xs #{} Groups,
findall C Dups {
  get Groups _V [A, B . Rest],
  list_member [A, B . Rest] C
}.

list >> group_by_value
| [] Groups Groups |.
| [C . T] Acc Groups |
value C V,
get Acc V [] Cs,
put Acc V [C . Cs] Next,
group_by_value T Next Groups.
