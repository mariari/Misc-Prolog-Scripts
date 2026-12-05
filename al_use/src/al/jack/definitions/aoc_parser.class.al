@aoc_parser
#{super => [number_syntax, string_syntax], metaclass => grammar}.

aoc_parser >> numbers
| Grammar Input After [H . T] |
blanks Grammar Input After_2 _,
integer Grammar After_2 After_3 H,
unless Grammar After_3 After_4 (digit _),
numbers Grammar After_4 After T.
| Grammar Input After [] |
blanks Grammar Input After _.

aoc_parser >> numbers_basic
| Grammar Input Input [] |.
| Grammar Input After [H . T] |
integer Grammar Input After_2 H,
= After_2 ["\n" . Input_2],
numbers_basic Grammar Input_2 After T.

aoc_parser >> row
| Grammar Input After R C [#{x => R, y => C} . Ps] Tail |
cell Grammar Input After_2 1,
call [C, C1] {= C1 (+ C 1)} [C, C1],
row Grammar After_2 After R C1 Ps Tail.
| Grammar Input After R C Ps Tail |
cell Grammar Input After_2 0,
call [C, C1] {= C1 (+ C 1)} [C, C1],
row Grammar After_2 After R C1 Ps Tail.
| Grammar Input Input _R _C Tail Tail |.

aoc_parser >> cell
| Grammar Input Rest 1 |
= Input ["\#" . Rest].
| Grammar Input Rest 0 |
= Input ["." . Rest].

aoc_parser >> grid
| Grammar Input After R Ps |
row Grammar Input After_2 R 0 Ps Rest,
= After_2 ["\n" . Input_2],
call [R, R1] {= R1 (+ R 1)} [R, R1],
grid Grammar Input_2 After R1 Rest.
| Grammar Input Input _R [] |.
