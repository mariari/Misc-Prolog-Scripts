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
