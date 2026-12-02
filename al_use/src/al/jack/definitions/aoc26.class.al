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

aoc26 >> day2_p2
| Self S Answer |
split S "\n" [SL . _],
explode SL Cs,
lambda [Color, K] L {
  {
    = Color "r",
    = K -6
  } ; {
    dif Color "r",
    color_rem Self Color N,
    = K (- 0 N)
  }
},
sort_by Cs L MaxDistance,
move_bot Self MaxDistance Answer.

aoc26 >> color_rem
| _ "r" 0 |.
| _ "o" 1 |.
| _ "y" 2 |.
| _ "g" 3 |.
| _ "b" 4 |.
| _ "v" 5 |.

aoc26 >> day2_p1
| Self S Answer |
split S "\n" [SL . _],
explode SL Cs,
move_bot Self Cs Answer.

aoc26 >> move_bot
| Self Cs Answer |
lambda [Curr, Color, Next] L {color_step Self Curr Color Next},
fold_left Cs L 0 Answer.

aoc26 >> color_step
| Self Current_Space Color Next_Space |
= C (rem Current_Space 6),
color_rem Self Color N,
>= C N,
= N6 (+ N 6),
distance N6 C Move,
= Next_Space (+ Current_Space Move).
| Self Current_Space Color Next_Space |
= C (rem Current_Space 6),
color_rem Self Color N,
< C N,
distance N C Move,
= Next_Space (+ Current_Space Move).
