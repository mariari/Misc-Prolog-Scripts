@high_card
#{super => hand, ivars => [#{name => high}, #{name => high2}]}.

high_card >> tier

| _Self 10 |.


high_card >> init

| Self Args Self |
call_next_method Self Args Self,
get Self cards Cards,
find_high Self Cards High,
remove Cards High CardsRemoved,
find_high Self CardsRemoved High2,
set_slot Self high High,
set_slot Self high2 High2.


high_card >> value

| Self Value |
get Self high Card,
value Card Value.


high_card >> find_high

| _Self Cards High |
max_by Cards value High.
