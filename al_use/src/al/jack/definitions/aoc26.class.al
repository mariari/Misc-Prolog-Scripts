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


aoc26 >> tree_corners

| _ P1 P2 P3 P4 |
= X [P1, P2, P3, P4],
= P1 #{x => X1, y => Y1},
= P2 #{x => X2, y => Y2},
= P3 #{x => X3, y => Y3},
= P4 #{x => X4, y => Y4},
> C 0,
= 0 (- X1 X3),
= 0 (- X2 X4),
= 0 (- Y1 Y2),
= 0 (- Y3 Y4),
= C (- X4 X1),
= C (- Y4 Y1),
= C (- X2 X1),
= C (- Y4 Y2),
= C (- Y3 Y1).


aoc26 >> day3p1

| Self Text Length |
phrase aoc_parser (grid 0 Points) Text,
findall [P1, P2, P3, P4] Ps {
  tree_corners Self P1 P2 P3 P4,
  member Points P1,
  member Points P2,
  member Points P3,
  member Points P4,
  = P1 #{x => X1, y => Y1},
  = P4 #{x => X4, y => Y4},
  label X1,
  label Y1,
  label X4,
  label Y4
},
length Ps Length.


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
