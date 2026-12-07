number >> distance

| A B N |
>= A B,
= N (- A B).

| A B N |
< A B,
= N (- B A).


number >> choose

| N K A |
>= N K,
= NK (- N K),
factorial N NBang,
factorial K KBang,
factorial NK NKBang,
= A (/ NBang (* NKBang KBang)).


number >> pentagonal

| N M |
> N 0,
= T (- (* 6 N) 1),
= (* T T) (+ (* 24 M) 1).

method_comment number pentagonal "M = N(3N - 1) / 2 + 1, but we have factored into square 4a + b^2".
