@hand
#{super => object, ivars => [#{default => [], name => cards}]}.

hand >> determine_hand

| Self Hand |
findall H Hands {
  super Class hand,
  get Self cards Cards,
  new Class #{cards => Cards} H
},
min_by Hands tier Hand.


hand >> value

| _Self _Val |
fail.


hand >> tier

| _Self _Val |
fail.
