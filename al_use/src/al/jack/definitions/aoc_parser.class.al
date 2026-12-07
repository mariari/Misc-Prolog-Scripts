@aoc_parser
#{super => [number_syntax, string_syntax], metaclass => grammar}.

defrule aoc_parser (numbers [H . T])
[blanks _, integer H, unless (digit _), numbers T].
defrule aoc_parser (numbers []) [blanks _].


defrule aoc_parser (numbers_basic []) [].
defrule aoc_parser (numbers_basic [H . T])
[integer H, "\n", numbers_basic T].


defrule aoc_parser (row R C [#{x => R, y => C} . Ps] Tail)
[cell 1, where [C, C1] {= C1 (+ C 1)}, row R C1 Ps Tail].
defrule aoc_parser (row R C Ps Tail)
[cell 0, where [C, C1] {= C1 (+ C 1)}, row R C1 Ps Tail].
defrule aoc_parser (row _R _C Tail Tail) [].


defrule aoc_parser (cell 1) ["\#"].
defrule aoc_parser (cell 0) ["."].


defrule aoc_parser (grid R Ps)
[row R 0 Ps Rest, "\n", where [R, R1] {= R1 (+ R 1)}, grid R1 Rest].
defrule aoc_parser (grid _R []) [].
