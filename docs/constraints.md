# How much does a comparison need?

For writing Midnite, see [constraints](language.md#constraints). This is the
argument for the inference rule, including where it stops. Three questions
have different answers:

1. Which operations must the caller supply?
2. Which implementation runs at a particular use?
3. Does that implementation compare the right things?

The compiler decides the first two. A type's author still has work to do.

## A rule per operation and type constructor

Consider this [filter](../test/equality.t/Filter.nite):

```midnite
type Filter<row, value> =
    | In(P.Projection<row, value>, I.Interval<value>)
    | Not(Filter<row, value>)
```

A [projection](../test/equality.t/Projection.nite) compares paths. It doesn't
compare functions, rows or results. Two [intervals](../test/equality.t/Interval.nite)
with reversed endpoints are both empty. Even to test equality we need an
order on endpoints. Requiring `Eq` on every parameter would be **too strong**
for `row` and **too weak** for `value`.

Write `C(T)` for needing operation `C` at type `T`. Each rule has the form

```text
C(F<a₁, …, aₙ>)  requires  D₁(aᵢ₁) and … and Dₖ(aᵢₖ)
```

The parameters are distinct. An argument can occur in several prerequisites
or none. A missing rule forbids the operation; a rule with no prerequisites
permits it unconditionally. Only the module defining the type or the one
defining the constraint can supply a rule. Two different owners can't both
import one another. Neither a local callback nor the order of imports can
override a rule.

For a fixed set of valid rules, reduce a request on a known type by
substituting its arguments into the prerequisites. These are strictly
smaller types. Stop at variables, collecting the requested operations, or
fail at a missing rule. A conjunction takes the union. `Comparable` covers
`Eq`, so retain just `Comparable` when both are needed. The result for
`Eq(Filter<r, v>)` is `Comparable(v)`.

Why is this the weakest sufficient requirement? Treat each parameter as a
set of available operations, closed under `Comparable` implying `Eq` and
under `Exact` and `Fractional` each implying `Numeric`. Numeric constraints
don't supply comparisons, even when only `Rational` meets all of them.
At a variable the request is a membership test. At a constructor its only
rule is available exactly when **all** the smaller tests succeed.
By induction the conjunction of the remaining tests is necessary and
sufficient. This is relative to the signatures and operations in the
program. It doesn't exploit which clients happen to exist, which branches
run or whether a parameter will actually be used by the generated code.

Allowing alternative prerequisites breaks this argument. Suppose a key
could be compared given *either* equality on the payload *or* a serial
number. Neither test implies the other. Requiring both loses clients;
requiring neither admits a client with no comparison. Even if the two
implementations always agreed, no conjunction expresses the weakest answer.

## Deriving the rule, not expanding the data

Written implementations state their own contracts. Check the function,
or the field comparisons requested by `implement Eq for T`, on distinct
rigid arguments assuming only those contracts. Check every ordering rule
against the equality rule at those same arguments. The order can ask for
more, but it must guarantee the equality prerequisites. Generating equality
from the order instead could needlessly require ordered elements to compare
two containers.

With public constructors the comparison is fixed but its prerequisites
are unknown. [Structural derivation](../lib/semantics/equality.ml) starts
each such rule with no requirements. Reduce equality on every field of
every constructor using the current rules. Accumulate the resulting needs
on the parameters, or mark the rule unavailable. Revisit a rule when one
it consulted changes, **including** a rule that required nothing at the
time. This works across mutual recursion.

For [this declaration](../test/equality.t/turn.nite):

```midnite
type Turn<a, b> =
    | End(a)
    | Next(Turn<b, I.Interval<a>>)
```

| Pass | Requirements for `Eq(Turn<a, b>)` | New reason |
|---|---|---|
| 1 | `Eq(a)` | `End` stores `a` |
| 2 | `Eq(a), Eq(b)` | The recursive first argument is `b` |
| 3 | `Comparable(a), Eq(b)` | The second is `I.Interval<a>` |
| 4 | `Comparable(a), Comparable(b)` | Now the first needs an order |
| 5 | unchanged | `I.Interval<a>` also has an order given `Comparable(a)` |

Removing the interval order makes the last pass fail. Unfolding the type
instead would keep producing larger and larger nested intervals.

The iteration has a finite set of facts: one per operation and parameter
position, plus failure for each rule. Count implied facts too, so replacing
`Eq` by `Comparable` only adds information. Each change adds facts or
rules out a comparison. No change can introduce a new type parameter.

For minimality, consider **any** sufficient assignment of rules for the
same field comparisons, satisfying the ordering promise. Initially we
require no more than it does. If that holds before a step, the other
assignment must meet all the current field requests, by substitution and
the argument for conjunction above. So it must justify the new facts too.
At rest our rules themselves suffice, giving the least demands and hence
the greatest availability. This argument is for a particular recipe, not
a test for inhabited types or for the existence of some other equality
algorithm. Check written promises against the final rules before accepting.

## From requirements to calls

The [resolver](../lib/semantics/evidence.ml) selects an operation, not a
run-time test on an unknown representation. In a generic signature
`Comparable` passes two operations: the order and the **same** equality a
caller would supply for `Eq`. `==` uses just the equality. Calls respect
the entire signature; dropping a seemingly unused dependency can change
initialisation. A [key](../test/equality.t/Key.nite) can obtain both
operations from `Numbered`, which by itself implies neither one.

The cost is real. Even a generic sort that never tests equality receives
an equality argument. If that comparison reads the value being sorted,
the checker can reject an initialisation cycle. An order-only constraint
would avoid this dependency but could no longer justify using `==` in
that generic code. Count implicit arguments separately from the number of
closures actually built or allocated.

A function value captures its selection. A [recursive call](../test/Language/EqualityTest.nite)
can require a different selection next time. Binding the comparison that a
provider implements as an argument to its own helper is finite: selection
names the provider, it doesn't evaluate the body. Execution can still loop.
See [generic code](compiler.md#generic-code) and [invocation variance](effects.md#which-type-arguments-can-widen).

There is no general principal-types or termination claim here. `None == None`
leaves the element comparison undetermined. Reject it rather than inventing a
type, even though these particular constructors have no payload. Conversely,
an unused marker can remain open if no operation depends on it. Copying an
inferred signature may require an import to **name** an indirectly visible
type or constraint, as in [this client](../test/cli.t/evidence/indirect.nite).

## What equality means

Public construction must take equal fields to equal values. Matching must
take equal values to the same constructor and equal fields. Together these
force structural equality for ordinary finite data with equatable parts;
they don't force an order on constructors.

For an opaque type, choose an abstract value. Comparing private tree shapes
would distinguish [maps](../stdlib/Map.nite) built in different orders.
Comparing jobs only by deadline would merge jobs whose names clients can
read. Both can be equivalence relations. A useful check when there is a
public view and a rebuild function: if equal values have equal views,
equal views rebuild to equal values and rebuilding the view of each value
succeeds and gives it back up to equality, then equality **is** equality of
views. No particular conversion function has to exist.

Independent operations would allow ordering without equality. That's
useful for ranking jobs by deadline, but a tie there doesn't make two jobs
the same key. Midnite reserves `Comparable` for an order on the values
and lets a generic caller use both operations. For a ranking, give
`List.sort_by` the deadline as a key instead.

This is a choice of contract, not a reason every constraint should imply
another. Encoding and decoding can be useful independently. A future hash
collection would need equal keys to hash alike, even if hashing a value
on its own made no use of equality. Requiring both operations at the
collection boundary would still leave that law to the author. We don't
need a language for declaring implications to express that requirement.

Why ask for order ties to agree with equality? Compare membership of `y`
in a singleton `[x]` and in the corresponding set. One asks `x == y`;
the other asks whether the keys tie. Agreement for every singleton already
forces the two relations to coincide. For lawful total comparisons it's
also enough for ordinary membership on longer inputs. It doesn't license
replacing a short-circuiting scan with a sort that evaluates more comparisons,
or skipping an effectful callback on an equal input.

These are author obligations, not consequences of having evidence. Current
`Float` is an exception: two `NaN`s tie but aren't equal, and opposite zeros
are equal but have different reciprocals. The solver doesn't settle numerical
semantics. Don't infer substitution or optimisation rights from `Eq` alone.

## Checks and background

Run `dune runtest test/constraints test/equality.t --force` in the development
shell. The [profile matrix](../test/constraints/matrix.ml) checks inferred
and written signatures, calls and evidence counts under public, opaque and
explicit field rules. The [recursive oracle](../test/constraints/test_recursive.ml)
checks 4,096 mutually recursive pairs against 36 argument profiles each, from
both starting points. It follows concrete sets of available operations forwards
until a state repeats, without inferring prerequisites. [Execution tests](../test/equality.t/run.t)
check selected functions and rejection paths, including after a wait.

- Jones, [A theory of qualified types](https://web.cecs.pdx.edu/~mpj/pubs/rev-qual-types.pdf)
  and [Coherence for qualified types](https://web.cecs.pdx.edu/~mpj/pubs/RR-989.pdf):
  entailment, substitution and ambiguity. These results don't transfer
  wholesale to strict evaluation with failures and handlers.
- Gunter, Gunter & MacQueen, [An Abstract Interpretation for ML Equality Kinds](https://repository.upenn.edu/handle/20.500.14332/7715):
  interpreting recursive constructors over a finite domain. Here the facts
  can request different operations on different parameters.
- Bottu et al., [Coherence of Type Class Resolution](https://people.cs.kuleuven.be/~tom.schrijvers/Research/papers/icfp2019a.pdf):
  the risk of different evidence for one goal. Midnite callers can't pass
  arbitrary dictionaries in place of implicit arguments.
- Reynolds, [Types, Abstraction and Parametric Polymorphism](https://www.cs.cmu.edu/~crary/819-f09/Reynolds83.pdf):
  relate representations by their abstract values, not their storage.
