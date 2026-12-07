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
