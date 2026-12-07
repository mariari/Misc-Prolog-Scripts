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


list >> occurrences

| [] _ 0 |.

| [X . T] X N |
= N (+ M 1),
occurrences T X M.

| [Y . T] X N |
dif X Y,
occurrences T X N.


list >> count_by

| [] [] |.
| [X] [[X, 1]] |.

| [X, X . T] [[X, N] . R] |
count_by [X . T] [[X, M] . R],
= N (+ M 1).

| [X, Y . T] [[X, 1] . R] |
dif X Y,
count_by [Y . T] R.
