@pair
#{super => hand, ivars => [#{name => pair}]}.

pair >> tier

| _Self 9 |.


pair >> init

| Self Args Self |
call_next_method Self Args Self,
get Self cards Cards,
duplicates Cards DupedCards,
find_pair Self DupedCards Pair,
set_slot Self pair Pair.


pair >> value

| Self Value |
get Self pair Card,
value Card Value.


pair >> find_pair

| _Self Cards Pair |
max_by Cards value Pair.
