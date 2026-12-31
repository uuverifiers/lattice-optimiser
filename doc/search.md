# Search algorithm and correctness

This document describes how the library finds maximal and optimal feasible
objects, how lattices take part in the search through the method `notBelow`,
and why the results are correct.

## Setting

A lattice is finite, with order `<=`. Two assumptions are made about the
functions given by the user; the results can be wrong if they do not hold.

- **Feasibility is downward-closed:** if `x <= y` and `y` is feasible, then `x`
  is feasible.
- **Scores are monotone:** if `x <= y`, then `score(x) <= score(y)`.

All functions in `Algorithms` get a feasible `lowerBound`, and only consider
objects above it. In this document, *above* and *below* include equality.

## Overview

The functions in `Algorithms` repeat two steps until there is no new object:

1. `IncomparablesSolver` finds a feasible object that is incomparable to all
   constraints. The constraints describe the regions that are already explored.
2. The object is extended to a maximal feasible one (`maximizeHelp`), possibly
   stopping early. The result is added as a new constraint.

`IncomparablesSolver` in turn calls `notBelow`, which is implemented by each of
the lattices.

## The method `notBelow`

`notBelow(lowerBound, comps)` **requires** that `lowerBound` is feasible, that
`comps` is non-empty, and that `lowerBound <= c` for all `c` in `comps`.

It **returns** a set `S` of feasible objects above `lowerBound` such that:

- **(Progress)** For every `u` in `S`, there is **some** `c` in `comps` with
  `!(u <= c)`.
- **(Coverage)** For every feasible `o` above `lowerBound` with `!(o <= c)` for
  **all** `c` in `comps`, there is some `u` in `S` with `u <= o`.

Elements of `S` can still be below some of the constraints, and they can be
above a constraint. `S` can contain comparable objects. The order of `comps` is
only a hint.

The two conditions are deliberately different. An implementation that only
looks at a single constraint satisfies both, and a lattice that can do better
can take all constraints into account. Since the elements of `S` do not have to
exceed all constraints at once, infeasible objects are discovered early.

### Why "not below", and not "incomparable"?

The notion can be split up for products: `(o1, o2)` is not below `(c1, c2)` if
and only if `o1` is not below `c1`, or `o2` is not below `c2`. Incomparability
does not have this property, since one component can be greater and the other
one smaller.

`incomparableFeasibleObjects(lowerBound, c)` is derived from `notBelow`. In the
main case `lowerBound <= c`, it removes the objects above `c` from
`notBelow(lowerBound, Seq(c))`. This does not affect coverage: if `o` is
incomparable to `c` and `u <= o`, then `u` is not above `c`, because otherwise
`c <= u <= o`.

## IncomparablesSolver

Let `C` be the set of constraints. A *solution* is a feasible object that is
incomparable to all elements of `C`. The function `solve(x)`, for a feasible
`x`, looks for a solution above `x`:

    solve(x):
      if x is above an exhausted object:  return None
      if x is above some c in C:          return None
      V = { c in C | x <= c }
      if V is empty:                      return x
      for u in notBelow(x, V):
        if solve(u) finds a solution s:   return s
      return None

Whenever `solve(x)` returns `None`, `x` is *exhausted*: there is no solution
above `x`. Some of the exhausted objects are stored, and used in the first line.

**Termination.** Let `V(x)` be the set `V` computed for `x`. For `u` in
`notBelow(x, V(x))` we have `x <= u`, and therefore `V(u)` is a subset of
`V(x)`. Because of (Progress) it is a strict subset. The depth of the recursion
is therefore at most the number of constraints plus one.

**A returned object is a solution.** If `x` is returned, then `x` is feasible,
not above any constraint, and not below any constraint, since `V` is empty.

**If the result is `None`, there is no solution above `x`.** Consider the places
at which `None` is returned:

- `x` is above an exhausted object `e`. Solutions above `x` would also be above
  `e`.
- `x` is above a constraint `c`. All objects above `x` are then above `c`, and
  not incomparable to `c`.
- The loop does not find a solution. Suppose that there is a solution `o` above
  `x`. It is not below any constraint in `V`, so that `u <= o` for some `u` in
  `notBelow(x, V)`, by (Coverage). By induction, `solve(u)` would have found a
  solution.

### Exhausted objects

Exhausted objects can be kept between calls:

- Adding constraints can only remove solutions, so an exhausted object stays
  exhausted.
- The property does not depend on the lower bound of the search.

Storing fewer objects never affects correctness, only the amount of repeated
work. This is used in several ways:

- An object is only stored if at least `MinSteps` recursive calls were needed.
  In lattices with many objects that fail immediately, such as intervals with a
  big range, comparisons with stored objects would otherwise dominate.
- A new object replaces the stored objects above it, which it implies, and
  inherits their use counts.
- If there are more than `maxExhausted` objects, the one that was used least
  often is removed.

### Order of the constraints

The order does not affect correctness. The solver passes on the most recent
constraints first. Earlier versions counted how often a constraint led to
backtracking, and reordered the constraints dynamically. Since `notBelow`
receives all constraints this has no measurable benefit, and was removed.

Number of predicate calls relative to dynamic reordering (geometric mean):

| Order | Benchmarks | Larger instances |
| --- | ---: | ---: |
| most recent constraint first | 1.00 | 1.00 |
| oldest constraint first | 1.04 | 1.57 |

## Implementations of `notBelow`

In the following, `l` is the lower bound, and `o` is an arbitrary feasible
object above `l` that is not below any of the constraints. For (Coverage), we
have to find some `u <= o` among the returned objects. Such a `u` is feasible,
because feasibility is downward-closed.

### Bit-sets

Let `c` be the largest constraint. The method returns `l + t` for all elements
`t` that are not in `c`.

- (Progress) `l + t` is not a subset of `c`.
- (Coverage) `o` is not a subset of `c`, and contains some `t` that is not in
  `c`. Then `l + t` is a subset of `o`.

Every constraint would be correct; the largest one leads to the smallest number
of objects.

### Filters

The objects returned by the underlying lattice are filtered using the predicate.
(Progress) is inherited. For (Coverage), `o` is also feasible in the underlying
lattice, which returns some `u <= o`. Since `o` satisfies the predicate, so does
`u`, and it is not removed.

### Products

Let `c = (c1, c2)` be the first constraint, and `l = (l1, l2)`. There are two
cases:

1. **`o2` is not below `c2`.** Consider in addition the constraints `(d1, d2)`
   in which `d1` is the top element. Since `o1 <= d1`, also `o2` is not below
   `d2`. The second component is therefore covered by `notBelow(l2, D2)`, where
   `D2` consists of `c2` and those `d2`. The objects `(l1, u2)` are returned.
2. **`o2 <= c2`.** For all constraints `(d1, d2)` with `c2 <= d2` we have
   `o2 <= d2`, so that `o1` is not below `d1`. This includes `c` itself. The
   first component is covered by `notBelow(l1, D1)`, where `D1` consists of
   those `d1`. The objects `(u1, l2)` are returned.

This shows (Coverage). For (Progress), a component that is not below `d1` or
`d2` implies that the pair is not below `(d1, d2)`.

In **dependent products**, the feasibility of the second component depends on
the first one. For case 1, the lattice belonging to `l1` is used: if `(o1, o2)`
is feasible, then so is `(l1, o2)`. In case 2 it has to be checked in addition
that `(u1, l2)` is feasible, which is implied by the feasibility of `o`.

### Intervals

Only the maximal constraints matter: an interval is not below any constraint if
and only if it is not below any maximal one. Let `[a_1, b_1], ..., [a_n, b_n]`
be the maximal non-empty constraints, sorted such that the `a_i` are strictly
increasing. The `b_i` are then strictly increasing as well.

An interval `o = [x, y]` is not below `[a_i, b_i]` if and only if `x < a_i` or
`y > b_i`. Let `k` be the number of constraints with `a_i <= x`. These are the
first `k` ones, and it follows that `y >= b_k + 1` (if `k > 0`) and
`x <= a_(k+1) - 1` (if `k < n`).

**The lower bound is a non-empty interval `[p, q]`.** All constraints contain
`[p, q]`. For each `k = 0, ..., n`, the method returns
`[a_(k+1) - 1, b_k + 1]`, using the limit `p` for `k = n`, and `q` for `k = 0`.
The interval for the `k` defined above is below `o`.

**The lower bound is the empty interval.** The method returns

- the points of the range that are not contained in any constraint,
- `[a_(k+1) - 1, b_k + 1]` for neighbouring constraints without a point in
  between,
- for infinite intervals: the interval that consists of the first point of the
  range and is unbounded below, if the first constraint starts with this point;
  and similarly for the last point.

If `o` contains a point outside of all constraints, then this point is below
`o`. Otherwise:

- If `0 < k < n`, there is no point between the constraints `k` and `k + 1`,
  since `o` would contain such a point. Then `[a_(k+1) - 1, b_k + 1]` is below
  `o`.
- If `k = 0`, then `x < a_1`. Since `o` does not contain a point outside of the
  constraints, `o` has to be unbounded below, and `a_1` has to be the first
  point of the range. The interval of the third kind is below `o`.
- The case `k = n` is symmetric.

All returned intervals exceed all constraints, which is stronger than
(Progress). In contrast to considering one constraint at a time, points inside
of constraints are never enumerated. This is essential for big ranges.

### Inverted intervals

In the inverted lattice, `o <= c` means that `o` contains `c`, and the lower bound
`[p, q]` contains all constraints. If some constraint is empty, there are no
solutions. Otherwise, only the constraints that do not contain other constraints
matter. Let `[a_1, b_1], ..., [a_n, b_n]` be those constraints, sorted such that
the `a_i` and the `b_i` are strictly increasing.

A non-empty interval `o = [x, y]` does not contain `[a_i, b_i]` if and only if
`x > a_i` or `y < b_i`. Let `k` be the number of constraints with `a_i < x`. These
are the first `k` ones, and it follows that `x >= a_k + 1` (if `k > 0`) and
`y <= b_(k+1) - 1` (if `k < n`). For each `k = 0, ..., n`, the method returns
`[a_k + 1, b_(k+1) - 1]`, using the limit `p` for `k = 0`, and `q` for `k = n`,
and leaving out empty intervals. The interval for the `k` defined above contains
`o`.

The empty interval is contained in all returned intervals. If there are none, the
empty interval itself is returned.

## Algorithms

### Maximisation

`maximizeHelp` starts with a feasible object, and maintains a feasible object
`current` and an object `upperBound` such that:

> `current <= upperBound`, and all feasible objects above `current` are below
> `upperBound`.

`upperBound` is initially the top element. Replacing `current` with a greater
feasible object preserves the second part. If an object `next > current` is
infeasible, then a feasible object above `current` is not above `next`, and is
therefore below the result of `oneStepDifference(current, next)`, if there is
one. This result is used to refine `upperBound`. If none of the successors of
`current` that are below `upperBound` is feasible, then `current` is maximal.

### All maximal objects

`maximalFeasibleObjects` adds each maximal object that is found as a constraint.

- **No object is returned twice.** The solver returns an object `s` that is not
  below any constraint. The maximal object `m >= s` is not below any
  constraint either, and is different from all of them.
- **No object is missed.** Different maximal objects are incomparable. A maximal
  object that has not been found would be a solution, and the solver would not
  return `None`.

### Optimal objects

`optimalFeasibleObjects` maintains the best score found so far, and stops the
maximisation if the score of `upperBound` is smaller. In this case, the
constraint is `b = upperBound` instead of a maximal object. No optimal object is
lost:

- Objects below `b` have at most the score of `b`, and are not optimal.
- There are no feasible objects strictly above `b`: they would be above
  `current`, and therefore below `b`.

Each new constraint is above the object returned by the solver, and therefore
not below any earlier constraint. This means that constraints are never
repeated, and that the search terminates. When the solver returns `None`, each
optimal maximal object is comparable to some constraint. It cannot be comparable
to a constraint of the form `b`, and thus has to be one of the maximal objects
that were found.

`anytimeOptimalFeasibleObjects` runs the same search, but on a lattice whose
methods throw the exception `SearchTimeout` in case of a timeout. The objects
returned after a timeout are the maximal objects with the best score so far, or
the object `current` of the interrupted maximisation if it has a greater score
or no maximal object has been found yet. Both are feasible. Caches remain correct
since they are only updated after a predicate has returned.

### Meet of the maximal objects

`maximalFeasibleObjectMeet` maintains the meet `M` of the maximal objects found
so far, and stops the maximisation if `M <= current`. The constraint is then
`n = current`, which is feasible, but not necessarily maximal.

Since `n` is feasible, a maximal object `o` that is comparable to `n` satisfies
`n <= o`, and thus `M <= n <= o`: it does not change the meet. This remains the case later, since
`M` only becomes smaller. When the solver returns `None`, all maximal objects
have either been found, or are above `M`. The search can also stop as soon as
`M` is equal to the lower bound.

This is the only algorithm in which there can be feasible objects strictly above
a constraint. The solver does not return those, but they would also be harmless.

## Caches

Filters with caches (`PredicateCache`) store objects for which the predicate is
known to be true or false. Since feasibility is downward-closed, this determines
the value for all objects above or below them, respectively. Caches reduce the
number of predicate calls, and do not affect the results.

## Tests

`LatticeLaws` checks the contracts exhaustively on small lattices, among them
(Progress) and (Coverage) for all sequences of one or two constraints, and
compares the results of the algorithms with a brute-force search.
`AlgorithmsTests` checks `IncomparablesSolver` for arbitrary constraints.
