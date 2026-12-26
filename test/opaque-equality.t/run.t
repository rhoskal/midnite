The same client and reference page for one list and two stacks. One
history leaves the items on the front and the other on the back.
Equality, including through a queue of queues, sees only dequeue order.

  $ cp history.nite one/
  $ midnite docs one/Queue.nite --format markdown -o one-docs
  Documented one/Queue.nite in one-docs
  $ midnite docs Queue.nite --format markdown -o two-docs
  Documented Queue.nite in two-docs
  $ diff -r one-docs two-docs
  $ midnite run one/history.nite
  Some(Comparison(direct = [1, 2], removed = 0, rest = [1, 2], logical = True, operator = True, nested = True, member = True, outer = True))
  $ midnite run history.nite
  Some(Comparison(direct = [1, 2], removed = 0, rest = [1, 2], logical = True, operator = True, nested = True, member = True, outer = True))

Removing the type from the header, or removing the header altogether,
keeps the same implementation. Only the split between the stacks differs.

  $ for header in 'module Trial exposing (Queue, main)' 'module Trial exposing (main)' ''; do
  >   echo "$header" > Trial.nite
  >   awk '/^type Queue/ { body = 1 } body' Queue.nite >> Trial.nite
  >   echo 'main = [Queue(front = [], back = [2, 1])] == [Queue(front = [1, 2], back = [])]' >> Trial.nite
  >   midnite run Trial.nite
  > done
  True
  True
  True

The order and equality see the same elements despite different roots.
Sets and maps compare entries with their own equality, not tree shape.

  $ midnite run trees.nite
  Comparison(balanced = [1, 2, 3], skewed = [1, 2, 3], logical = True, operator = True, order = Order.Equal, in_list = True, in_set = True, sets = True, maps = True)

Syntax tree shape, instants and JSON spellings still matter.

  $ midnite run values.nite
  [True, True, True, True, True, True]

Neither client imports Queue. A changing list depth needs a new comparison
at each turn. Two histories match, but reversing the elements does not.
The documentation runner must use the same comparison as other clients.

  $ midnite run same.nite
  [True, True, True, False, True, True, True]
  $ midnite test Histories.nite
  The 3 examples of Histories.nite are `True`

Compare long lists and recursive chains of queues on the default stack.

  $ midnite build large.nite -o out/large.mjs
  Compiled large.nite to out/large.mjs
  $ node --input-type=module -e 'import { main } from "./out/large.mjs"; console.log(main);'
  true

The last field can go through Option, Pair, a mutual recursion, or a
change of evidence. Don't rely on the larger stack of midnite run.

  $ midnite build tails.nite -o tails/main.mjs
  Compiled tails.nite to tails/main.mjs
  $ node --input-type=module -e 'import { main } from "./tails/main.mjs"; console.log(main);'
  true
