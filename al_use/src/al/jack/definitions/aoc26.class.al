@aoc26
#{super => object, ivars => [#{default => none, name => data}]}.

aoc26 >> load
| Self Path |
new effect #{arguments => [Path], operation => read, provider => file} R,
on_completion R #{status => ok, value => Text} G {set_slot Self data Text},
await G.

aoc26 >> day1_p2
| _ Text Answer |
parse aoc_parser (numbers_basic Numbers) Text,
sort Numbers SNumbers,
count_by SNumbers Counts,
lambda [[_, C], C] Key {pass},
sort_by Counts Key ByCount,
take ByCount 3 Top,
lambda [Acc, [V, _], Res] Mul {= Res (* V Acc)},
fold_left Top Mul 1 Answer.

aoc26 >> day1_p1
| _ Text Answer |
parse aoc_parser (numbers_basic Numbers) Text,
sort Numbers SNumbers,
count_by SNumbers Counts,
lambda [[_, C], K] Key {= K (- 0 C)},
sort_by Counts Key ByCount,
take ByCount 3 Top,
lambda [Acc, [V, _], Res] Mul {= Res (* V Acc)},
fold_left Top Mul 1 Answer.
