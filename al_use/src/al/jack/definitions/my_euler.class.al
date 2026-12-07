@my_euler
#{super => value}.

my_euler >> lattice_move

| _ (point X Y) (point X1 Y) |
= X1 (+ X 1).

| _ (point X Y) (point X Y1) |
= Y1 (+ Y 1).


my_euler >> lattice_path

| Self (point X Y) (point X Y) [] |.

| Self From To [From . R] |
= From (point FX FY),
= To (point TX TY),
>= TX FX,
>= TY FY,
dif [FX, FY] [TX, TY],
lattice_move Self From Next,
lattice_path Self Next To R.


my_euler >> problem15

| Self From To Number |
findall P Paths {lattice_path Self From To P},
length Paths Number.


my_euler >> problem15_fast

| Self (point N N) A |
= DoubleN (* 2 N),
choose DoubleN N A.


my_euler >> problem31

| _ Amount Ways |
findall 1 Hits {
  = A1 (* P1 1),
  = A2 (* P2 2),
  = A3 (* P3 5),
  = A4 (* P4 10),
  = A5 (* P5 20),
  = A6 (* P6 50),
  = A7 (* P7 100),
  = A8 (* P8 200),
  sum [A1, A2, A3, A4, A5, A6, A7, A8] Amount,
  >= P1 0,
  <= P1 Amount,
  = Max2 (/ Amount 2),
  >= P2 0,
  <= P2 Max2,
  = Max3 (/ Amount 5),
  >= P3 0,
  <= P3 Max3,
  = Max4 (/ Amount 10),
  >= P4 0,
  <= P4 Max4,
  = Max5 (/ Amount 20),
  >= P5 0,
  <= P5 Max5,
  = Max6 (/ Amount 50),
  >= P6 0,
  <= P6 Max6,
  = Max7 (/ Amount 100),
  >= P7 0,
  <= P7 Max7,
  = Max8 (/ Amount 200),
  >= P8 0,
  <= P8 Max8,
  label_range [P8, P7, P6, P5, P4, P3, P2, P1] 0 Amount
},
length Hits Ways.


my_euler >> problem44

| _ SmallestDistance |
dif X Y,
pentagonal X PX,
pentagonal Y PY,
distance PX PY Distance,
= PXY (+ PX PY),
pentagonal S PXY,
pentagonal D Distance,
label_range [X, Y, S, D] 1 10000.
