# lattice-optimiser

A Scala library for optimisation problems on lattices. Given a finite lattice,
a feasibility predicate, and an objective function, the library can

- enumerate all maximal feasible objects,
- compute the feasible objects with maximum score, and
- compute the meet of all maximal feasible objects, i.e., what they all have
  in common.

Many problems have this shape: MaxSAT and MaxSMT, minimal hitting sets, or
finding the smallest change that repairs a program. Among others, the
library was developed for optimising Horn solvers, in which one feasibility check
can be a call to a solver. The search algorithms are therefore designed to need
few such checks.

The library provides a monadic interface for constructing lattices: complex
lattices are built from simple ones using `map`, `flatMap`, and `filter`, or
equivalently using [for-comprehensions](#for-comprehensions).

The library is work in progress, and interfaces can still change.

## Example

We want to pack a rucksack with the most valuable items, but can carry at most
9 kg:

```scala
import lattopt.lattices._
import lattopt.algorithms._
import lattopt.util._

object Rucksack extends App {
  implicit val randomData : RandomDataSource = new SeededRandomDataSource(1)

  val weights = Map("tent" -> 5, "stove" -> 3, "food" -> 4, "camera" -> 2)
  val values  = List("tent" -> 10, "stove" -> 4, "food" -> 7, "camera" -> 3)

  // all sets of items, scored by their total value
  val lattice =
    PowerSetLattice.withScores(values) filter {
      items => items.toSeq.map(weights).sum <= 9
    }

  // the sets to which no further item can be added
  for (x <- Algorithms.maximalFeasibleObjects(lattice)(lattice.bottom))
    println(s"${lattice.getLabel(x)}, value ${lattice.toScore(x)}")

  // the best sets
  for (x <- Algorithms.optimalFeasibleObjects(lattice)(lattice.bottom))
    println(s"optimal: ${lattice.getLabel(x)}")
}
```

There are four maximal sets: `{tent, food}` with value 17, `{tent, stove}` and
`{stove, food, camera}` with value 14, and `{tent, camera}` with value 13. The
first one is optimal.

## Installation

Building the library requires [sbt](https://www.scala-sbt.org) and JDK 17 or
newer. The library supports Scala 2.11 (the default), 2.12, and 2.13.

    sbt compile    # compile with Scala 2.11
    sbt +compile   # compile with all versions
    sbt run        # print some example lattices

The library is not yet available from a public repository. To use it in another
project on the same machine, run `sbt +publishLocal`, which publishes it for all
supported Scala versions, and add the following line to the `build.sbt` of that
project:

    libraryDependencies += "lattopt" %% "lattopt" % "0.1"

### Use from Scala 3

The library is not written or compiled with Scala 3 itself, but Scala 3 applications can use
the version for Scala 2.13:

    libraryDependencies +=
      ("lattopt" %% "lattopt" % "0.1").cross(CrossVersion.for3Use2_13)

In Scala 3, a lattice has to be stored in a `val` before calling
`filterWithBounds` or `filterObjectsWithBounds` on it, as in the
[example below](#expensive-feasibility-checks). Otherwise, the compiler reports a
type error.

## Concepts

An `OptLattice[Label, Score]` is a finite lattice with the following additional
components:

- **Labels.** Lattice objects have an internal type `LatticeObject`, which
  belongs to the particular lattice. `getLabel` translates an object to the
  value it stands for, for instance a set of strings.
- **Feasibility.** `isFeasible` says which objects are solutions. It has to be
  *downward-closed*: every object below a feasible object is feasible as well.
  If `bottom` is infeasible, then there are no feasible objects at all.
- **Scores.** `toScore` is the objective function, which is maximised. It has
  to be *monotone*: larger objects cannot have a smaller score.

> [!IMPORTANT]
> The library does not check that feasibility is downward-closed and that
> scores are monotone, except for some assertions about `bottom` and `top`. If
> one of the conditions is violated, the results can be wrong.

## Defining lattices

### Basic lattices

| Constructor | Labels | Order | Score |
| --- | --- | --- | --- |
| `BitSetLattice(n)` | subsets of `{0, ..., n-1}`, as `BitSet` | ⊆ | size |
| `BitSetLattice.inverted(n)` | the same | ⊇ | number of elements left out |
| `PowerSetLattice(elements)` | subsets of `elements` | ⊆ | size |
| `PowerSetLattice.withScores(pairs)` | subsets of the first components | ⊆ | sum of the second components |
| `PowerSetLattice.inverted(elements)` | subsets of `elements` | ⊇ | number of elements left out |
| `PowerSetLattice.invertedWithCosts(pairs)` | subsets of the first components | ⊇ | negated sum of the second components |
| `BitSetLattice.withScores(scores)` | subsets of `{0, ..., n-1}` for `n` scores, as `BitSet` | ⊆ | sum of the scores of the elements |
| `BitSetLattice.product(widths)` | sequences of `BitSet`s, one for each width | ⊆ for each component | total size |
| `BitSetLattice.productWithScores(scores)` | the same, for one sequence of scores for each component | ⊆ for each component | sum of the scores of all elements |
| `PowerSetLattice.product(sets)` | sequences of subsets, one for each element of `sets` | ⊆ for each component | total size |
| `PowerSetLattice.productWithScores(sets)` | the same, for sequences of pairs | ⊆ for each component | sum of the second components |
| `BitSetLattice.invertedProductWithCosts(costs)` | sequences of `BitSet`s, for one sequence of costs for each component | ⊇ for each component | negated sum of the costs of all elements |
| `PowerSetLattice.invertedProductWithCosts(sets)` | sequences of subsets, for one sequence of pairs for each component | ⊇ for each component | negated sum of the second components |
| `IntervalLattice(l, u)` | intervals with limits in `{l, ..., u}`, including infinite ones, as pairs of `Option[BigInt]` | ⊆ | number of points in the range, plus one for each infinite side |
| `IntervalLattice(l, u, infinite = false)` | the same, but only finite intervals | ⊆ | number of points |
| `IntervalLattice.inverted(l, u)`, also with `infinite = false` | the same as for `IntervalLattice` | ⊇ | score of the largest interval, minus the score in `IntervalLattice` |

The given scores and costs must not be negative, since the score is not
monotone otherwise.

In the labels of an `IntervalLattice`, `None` stands for a missing limit, and the
empty interval is represented by `(Some(1), Some(0))`. The range can be large, but
enumerating all maximal intervals can require a feasibility check for each of its
points.

### Minimisation

Inverted lattices are used to search for minimal or cheapest sets, or for
minimal intervals. In an inverted powerset lattice, `bottom` is the set of all
elements, and going up in the lattice means removing elements. For instance, the
cheapest sets that contain an element of each of the given `groups`:

```scala
val groups = List(Set('a', 'b'), Set('b', 'c'), Set('c', 'd'))
val costs  = List('a' -> 1, 'b' -> 3, 'c' -> 1, 'd' -> 1)

val hittingSets =
  PowerSetLattice.invertedWithCosts(costs) filter {
    s => groups forall { g => g exists s }
  }

val cheapest =
  Algorithms.optimalFeasibleObjects(hittingSets)(hittingSets.bottom) map {
    x => hittingSets getLabel x
  }
// Set(Set('a', 'c'))
```

### Operations on lattices

| Method | Effect |
| --- | --- |
| `map(f)` | changes the labels |
| `withScore(f)` | defines the score as a function of the label |
| `mapScore(f)` | defines the score as a function of the previous score |
| `filter(p)` and variants | restricts the feasible objects, see [below](#expensive-feasibility-checks) |
| `a * b` | product of two lattices, with pairs as labels |
| `a flatMap f` | product in which the second lattice can depend on the label chosen in the first one |

All operations return a new lattice and leave the original one unchanged.

The score of a product is the pair of the two scores, compared
lexicographically. To optimise the sum instead, use `mapScore`:

```scala
val product = BitSetLattice(4) * BitSetLattice(6)
val summed  = product mapScore { case (s1, s2) => s1 + s2 }
```

Products of more than two lattices with the same type of labels and scores can be
constructed with `ProductLattice(factors)`. The labels are then sequences, and
the score is the sum of the scores of the factors:

```scala
val lattice =
  ProductLattice(for (n <- 1 to 10) yield (BitSetLattice(n) filter (_.size <= 3)))
```

This is faster than applying `*` repeatedly. If the factors are bit-sets or
power-sets without filters, `BitSetLattice.product` and `PowerSetLattice.product`
are faster still; see [doc/products.md](doc/products.md) for a comparison.

In `lat flatMap f`, the lattices returned by `f` can differ in their labels,
scores, and feasible objects, but they need to have the same underlying
objects and order. The result of `f` is cached, so `f` has to be a pure function of
its argument only.

### For-comprehensions

Since lattices provide `map`, `flatMap`, and `withFilter` (which is the same as
`filter`), they can be written as for-comprehensions:

```scala
val pairs =
  for (x <- BitSetLattice(4);
       y <- BitSetLattice(6);
       if !x(0) || !y(0))
  yield (x, y)
```

Internally, this will create a `DependentProductLattice` representing the product `BitSetLattice(4) * BitSetLattice(6)`. Feasible element are the pairs `(x, y)` with `!x(0) || !y(0)`.

## Searching

The search algorithms are methods of the object `Algorithms`. Each one takes a
lattice and a feasible object `lowerBound`, usually `lattice.bottom`, and only
considers objects above `lowerBound`. If `lowerBound` is infeasible, the methods
fail with an assertion error; when a lattice might have no feasible objects,
check `lattice.isFeasible(lattice.bottom)` first.

| Method | Result |
| --- | --- |
| `maximalFeasibleObjects` | iterator over all maximal feasible objects, computed on demand |
| `optimalFeasibleObjects` | set of the maximal feasible objects with the highest score |
| `anytimeOptimalFeasibleObjects` | the same, but returns the best objects found so far in case of a [timeout](#timeouts) |
| `maximalFeasibleObjectMeet` | meet of all maximal feasible objects |
| `maximize` | some maximal feasible object |

The results are lattice objects, use `getLabel` and `toScore` to interpret
them. The lattice has to be stored in a `val`, because the type of the objects
depends on it.

The algorithms need an implicit `RandomDataSource`. With a
`SeededRandomDataSource`, runs are reproducible. The seed can influence the
order of the results, the number of feasibility checks, and which object is
found by `maximize`, but not the answers of the other methods, unless there is a
timeout.

Set `Algorithms.debug = true` to print the progress of
`optimalFeasibleObjects` and `maximalFeasibleObjectMeet` to stderr.

### Timeouts

`anytimeOptimalFeasibleObjects` has a function `timeoutChecker` as additional
argument, and stops when this function returns `true`:

```scala
val deadline = System.currentTimeMillis + 1000

val result =
  Algorithms.anytimeOptimalFeasibleObjects(lattice)(
    lattice.bottom, () => System.currentTimeMillis > deadline)

if (!result.isOptimal)
  println("timeout, there might be better solutions")
for (x <- result.objects)
  println(lattice.getLabel(x))
```

After a timeout, the objects in the result are feasible, but might be neither
optimal nor maximal. If the timeout occurs early, the result can be just
`lowerBound`.

The function is not called while a predicate is being evaluated. Expensive
predicates should check for timeouts themselves, and throw the exception
`SearchTimeout`, which has the same effect. The result is only empty if this
happens already when checking `lowerBound`. The other search methods do not catch
the exception.

## Expensive feasibility checks

There are several methods to restrict the feasible objects. They give the same
answers, but differ in how often the predicate is evaluated:

| Method | When to use it |
| --- | --- |
| `filter` | The predicate is cheap. It can be evaluated repeatedly for the same object. |
| `cachedFilter` | The predicate is expensive. Results are cached, and also used for all objects for which they imply the answer: those below a feasible object, and those above an infeasible object. |
| `filterWithBounds` | The predicate is expensive and can explain its answer, for instance with an unsatisfiable core. The explanations are cached and rule out more objects at once. |

`filterObjects` and `filterObjectsWithBounds` are variants of `filter` and
`filterWithBounds` that work with lattice objects instead of labels.

The function given to `filterWithBounds` receives a label and two helper
functions:

- If the label is feasible, it returns `optFeasible(q)`. This goes up in the
  lattice as long as `q` holds, and all objects below the result are taken to be
  feasible.
- If the label is infeasible, it returns `optInfeasible(q)`. This goes down in
  the lattice as long as `q` holds, and all objects above the result are taken
  to be infeasible.

The function `q` is evaluated many times and should be cheap. Using the
expensive predicate itself as `q` can need more evaluations than `cachedFilter`.
In the following example, some pairs of numbers must not occur together, and
the first violated pair is the explanation:

```scala
val conflicts = List(Set(0, 1), Set(2, 3), Set(4, 5))

val subsets = PowerSetLattice(0 until 6)

val compatible =
  subsets filterWithBounds {
    (s, optFeasible, optInfeasible) =>
      conflicts find { c => c subsetOf s } match {
        case None    => optFeasible(_ => false)   // no better bound known
        case Some(c) => optInfeasible(s2 => c subsetOf s2)
      }
  }
```

Lattices with caches are not thread-safe. This includes lattices defined using
`cachedFilter`, `filterWithBounds`, `filterObjectsWithBounds`, or `flatMap`,
and hence also for-comprehensions with more than one generator.

## Comparison with SMT solvers

The library is mostly designed for optimisation in the presence of side conditions
(predicates) that cannot easily be encoded as SMT-LIB formulas, such as calls to a
Horn solver. If a problem can be expressed in SMT-LIB, it can also be solved using
optimising SMT solvers such as OptiMathSAT and Z3. On random instances of this
kind, with cheap predicates:

- For finding one optimum, the library is competitive for intervals, but slower
  than the solvers for rectangles with many obstacles and for larger independent
  sets. For rectangles with maximum area, which is a non-linear objective, it is
  faster unless there are many obstacles, using `filterObjectsWithBounds`.
- For enumerating all maximal intervals or rectangles, the library is usually
  faster, in particular if the predicate explains its answers using
  `filterObjectsWithBounds`.

See [doc/smt-comparison.md](doc/smt-comparison.md) for the results, and for how to
reproduce them.

## Development

The code is organised in three packages:

- `lattopt.lattices`: the interfaces `Lattice` and `OptLattice`, and all lattice
  classes. The comments in `Lattice.scala` define the contracts of the methods.
- `lattopt.algorithms`: the search algorithms and the cache for predicates.
  [doc/search.md](doc/search.md) explains the search and why it is correct.
- `lattopt.util`: helper classes.

### Tests

    sbt testFull                              # run all tests with Scala 2.11
    sbt +testFull                             # run all tests with all versions
    sbt "testOnly lattopt.LatticeLawsTests"   # run one test class

`LatticeLaws` contains exhaustive checks of the contracts of `Lattice` and
`OptLattice` and of the search algorithms; new lattices should be added to
`LatticeLawsTests`.

### Benchmarks

To evaluate an optimisation, record a baseline, apply the change, and compare:

    sbt "Test/runMain lattopt.bench.Benchmarks --csv old.csv"
    sbt "Test/runMain lattopt.bench.Benchmarks --compare old.csv"

The most important column is `calls`, the number of evaluations of the
feasibility predicate, which is reproducible. Runtimes of a few milliseconds
are too noisy to be compared. Use `--only TEXT` to select benchmarks.

## Publications

- Hossein Hojjat, Philipp Rümmer:
  [OptiRica: Towards an Efficient Optimizing Horn Solver](https://arxiv.org/abs/2211.12229).
  EPTCS 373, 2022. Describes the use of the library for solving MaxCHC problems.
- Hossein Hojjat, Philipp Rümmer, Jedidiah McClurg, Pavol Černý, Nate Foster:
  [Optimizing Horn Solvers for Network Repair](https://philipp.ruemmer.org/publications/optimizingHorn2016.pdf).
  FMCAD 2016. Best description of the algorithms implemented in the library.
- Jérôme Leroux, Philipp Rümmer, Pavle Subotić:
  [Guiding Craig Interpolation with Domain-specific Abstractions](https://doi.org/10.1007/s00236-015-0236-z).
  Acta Informatica 53(4), 2016.

## Licence

BSD 3-clause licence, see [LICENSE](LICENSE).
