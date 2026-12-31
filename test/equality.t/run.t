A projection is identified by its path, not the types it reads. Neither
operand of the first documentation example determines those types. The
runner must still call the selected comparison and be able to report a miss.

  $ midnite test --examples Filter.nite
  The 4 examples of Filter.nite are `True`
  $ midnite run paths.nite
  [True, True, True, True, True, True, False]
  $ mkdir wrong
  $ sed 's/== Projection.first()/== Projection.second()/' Projection.nite > wrong/Projection.nite
  $ midnite test --examples wrong/Projection.nite > log 2>&1
  [1]
  $ grep -E '^(left:|right:)' log
  left:  <Projection.Projection>
  right: <Projection.Projection>

Intervals need an order even to test equality. The client imports neither
provider. Its rows contain functions. The derived implementation agrees
with the written one, including through a generic call after a suspension.

  $ midnite check Filter.nite | grep '^#'
  # invariant: row
  # derives Eq where value : Comparable
  $ midnite docs --format=markdown -o api Filter.nite > /dev/null
  $ grep '^# ' api/Filter.md
  # Filter
  # invariant: row
  # derives Eq where value : Comparable
  $ midnite check client.nite
  fun check(low : a, high : a, row : Pair<a, b>) : List<Bool> where a : Numeric, a : Comparable
  fun again?(x : Filter<a, b>, y : Filter<a, b>, pause : () uses e -> Unit) uses e : Bool where b : Comparable
  main : Pair<List<List<Bool>>, Bool>
  $ midnite run client.nite
  Pair([[True, True, True, True, True], [False, False, False, False, False]], True)
  $ mkdir alone together
  $ midnite build Filter.nite -o alone/Filter.mjs
  Compiled Filter.nite to alone/Filter.mjs
  $ midnite build client.nite -o together/client.mjs
  Compiled client.nite to together/client.mjs
  $ for name in Interval Projection Filter; do cmp alone/$name.mjs together/$name.mjs || exit 1; done

A JavaScript caller can't infer a comparison from the representation. Two
reversed intervals have different fields but are equal, and an empty
interval precedes a nonempty one. Only the wrappers know the type.

  $ cat > bridge.nite <<'EOF'
  > import Interval as I
  > fun same?(x, y) = x == y
  > fun earlier?(x, y) = x < y
  > fun same_interval?(x : I.Interval<Int>, y : I.Interval<Int>) = same?(x, y)
  > fun earlier_interval?(x : I.Interval<Int>, y : I.Interval<Int>) = earlier?(x, y)
  > first = I.between(4, 3)
  > second = I.between(7, 2)
  > range = I.between(2, 3)
  > main = Pair(same?(first, second), earlier?(first, range))
  > EOF
  $ midnite build bridge.nite -o js/bridge.mjs
  Compiled bridge.nite to js/bridge.mjs
  $ node --input-type=module -e '
  > import * as api from "./js/bridge.mjs";
  > const { first, second, range, main } = api;
  > console.log("same$q" in api, "earlier$q" in api);
  > console.log(main.$0, api.same_interval$q(first, second));
  > console.log(main.$1, api.earlier_interval$q(first, range));
  > '
  false false
  true true
  true true

Hide the same constructors and request field comparisons. The parameter
names in the promise need not match the declaration. The client of this
version never has to see either field or its prerequisites' providers.

  $ mkdir opaque
  $ cp Projection.nite Interval.nite opaque/
  $ sed 's/Filter(\.\.)/Filter/' Filter.nite > opaque/Filter.nite
  $ echo 'implement Eq for Filter<r, v> where v : Comparable' >> opaque/Filter.nite
  $ cat > opaque/main.nite <<'EOF'
  > import Filter
  > fun same?(lo, hi) =
  >   List.contains?([Filter.first(lo, hi)], ~element = Filter.first(hi, lo))
  > main = [same?(1, 1), same?(2, 1), Filter.first(4, 1) == Filter.first(9, 8)]
  > EOF
  $ midnite docs --format=markdown -o hidden opaque/Filter.nite > /dev/null
  $ grep -E '^type |^# |^implement ' hidden/Filter.md
  # Filter
  type Filter<row, value>
  # invariant: row
  implement Eq for Filter<r, v> where v : Comparable
  $ midnite check opaque/main.nite
  fun same?(lo : a, hi : a) : Bool where a : Comparable
  main : List<Bool>
  $ midnite run opaque/main.nite
  [True, False, True]
  $ sed 's/v : Comparable/v : Eq/' opaque/Filter.nite > weaker.nite
  $ mv weaker.nite opaque/Filter.nite
  $ midnite check opaque/Filter.nite > log 2>&1
  [123]
  $ grep -E 'error:|hint:|this field' log
  opaque/Filter.nite:33:18: error: this `Eq` implementation can't compare all the fields of `Filter`
      |                                    ^^^^^^^^^^^^^^^^^ this field of `In` needs `Eq`
  hint: `Eq` for `I.Interval<a>` needs `a : Comparable`; replace `v : Eq` with `v : Comparable` in the implementation's `where` clause

Use keys from a third module as endpoints. The Ordered evaluator runs this
same suite with trimmed frames. The filter needs the order for empty ranges
and equality for the endpoints of nonempty ranges, both after the wait.

  $ midnite check test/RulesTest.nite | grep '^fun same?'
  fun same?(a : a, b : a, c : a, d : a) uses Task.Concurrent : Bool where a : Comparable
  $ midnite test test/RulesTest.nite --exact RulesTest.after_wait
  1 test passed

A previous successful instantiation mustn't make Interval<Bool> comparable.
The endpoints have Eq but not Comparable. Check every route, including a
written constraint and an inferred one, with the same library in scope.

  $ cat > base <<'EOF'
  > import Interval as I
  > good = I.between(1, 3) == I.between(1, 3)
  > bad = I.between(False, True)
  > fun same?(x, y) = x == y
  > fun written?(x : a, y : a) : Bool where a : Eq = x == y
  > EOF
  $ for use in 'bad == bad' 'same?(bad, bad)' 'written?(bad, bad)' '[bad] == [bad]' 'List.contains?([bad], ~element = bad)'; do
  >   { cat base; echo "main = $use"; } > bad.nite
  >   midnite check bad.nite > log 2>&1 && exit 1
  >   grep 'hint:' log || exit 1
  > done
  hint: `Eq` for `I.Interval<a>` needs `a : Comparable`; there is no implementation of `Comparable` for `Bool`
  hint: `Eq` for `I.Interval<a>` needs `a : Comparable`; there is no implementation of `Comparable` for `Bool`
  hint: `Eq` for `I.Interval<a>` needs `a : Comparable`; there is no implementation of `Comparable` for `Bool`
  hint: `Eq` for `List<a>` needs `a : Eq`; `Eq` for `I.Interval<a>` needs `a : Comparable`; there is no implementation of `Comparable` for `Bool`
  hint: `a` needs `Eq`; `Eq` for `I.Interval<a>` needs `a : Comparable`; there is no implementation of `Comparable` for `Bool`

The recursive field needs the same operations at different arguments.
Without the interval order even the first constructor loses equality.

  $ midnite check turn.nite | grep '^fun same?'
  fun same?(x : Turn<a, I.Interval<b>>, y : Turn<b, a>) : Bool where a : Comparable, b : Comparable
  $ midnite run turn.nite
  [True, False, True, False, True, True, False]
  $ mkdir weaker
  $ grep -v '^implement Comparable' Interval.nite > weaker/Interval.nite
  $ cp turn.nite weaker/
  $ midnite check weaker/turn.nite > log 2>&1
  [123]
  $ grep -E 'error:|hint:' log
  weaker/turn.nite:16:5: error: `==` can't compare values of type `Turn<a, b>`
  hint: `Eq` for `Turn<a, b>` needs `b : Comparable`; there is no implementation of `Comparable` for `I.Interval`

A custom prerequisite needn't imply Eq. Comparing a whole entry needs
both, while comparing keys alone works even on jobs containing functions.

  $ midnite check numbers.nite | grep '^fun .*?('
  fun same?(x : a, y : a) : Bool where a : K.Numbered
  fun unchanged?(x : a, y : a) : Bool where a : Eq, a : K.Numbered
  fun known?(x : a, y : a) : Bool where a : K.Numbered
  $ midnite run numbers.nite
  [True, False, True, False]
  $ midnite build numbers.nite -o numbered/app.mjs
  Compiled numbers.nite to numbered/app.mjs
  $ node --input-type=module -e '
  > import * as keys from "./numbered/Key.mjs";
  > import * as app from "./numbered/app.mjs";
  > console.log("number" in keys, "read" in keys, "key" in keys, app.main.$0);
  > '
  false false true true
  $ sed 's/same?(one, other)/unchanged?(one, other)/' numbers.nite > entry.nite
  $ midnite check entry.nite > log 2>&1
  [123]
  $ grep -E 'error:|hint:' log
  entry.nite:39:17: error: argument 1 of `unchanged?` must be a value whose type implements `Eq` and `K.Numbered`, but this is a Job
  hint: the `Job` constructor can hold functions; compare their results instead

Both keys fit the same type. The deferred action isn't called. The
comparison mustn't demand that the right action fits the *left* allowance.

  $ midnite run callbacks.nite
  [True, True, True, True, True, True, True]

An unrelated private callback mustn't make the type argument invariant.
The same client still works, with the same public interface.

  $ mkdir cached
  $ cp callbacks.nite cached/
  $ sed -e 's/item : a)/item : a, cache : () -> Int)/' -e 's/Key(item)$/Key(item, cache = fn () -> let assert False in 1)/' Key.nite > cached/Key.nite
  $ midnite run cached/callbacks.nite
  [True, True, True, True, True, True, True]
  $ midnite docs --format=markdown -o before Key.nite > /dev/null
  $ midnite docs --format=markdown -o after cached/Key.nite > /dev/null
  $ cmp before/Key.md after/Key.md
