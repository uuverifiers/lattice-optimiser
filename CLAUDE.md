# Working on lattice-optimiser

Scala library for finding maximal and optimal feasible objects in lattices.
Background: https://arxiv.org/abs/2211.12229 and
https://philipp.ruemmer.org/publications/optimizingHorn2016.pdf

## Commands

The build uses sbt 2, which needs JDK 17 or newer. The library itself is
written in Scala 2.11.

    sbt Test/compile
    sbt testFull                              # run all tests
    sbt "testOnly lattopt.LatticeLawsTests"   # run one test class

In sbt 2, `sbt test` skips tests with cached results; use `testFull` before
reporting that all tests pass. Use a time limit when running tests: errors in
the search algorithms or in caches can lead to non-termination.

## Code structure

- `lattices`: lattice classes. `Lattice` is the basic interface, `OptLattice`
  adds feasibility and scores and is what the algorithms work with.
- `algorithms`: the search (`Algorithms`), enumeration of incomparable objects
  (`IncomparablesSolver`), and caching of predicates (`PredicateCache` in
  `BoundsCache.scala`).
- `util`: helper classes.

## Rules

- Feasibility has to be downward-closed, and scores monotone. The search is
  incorrect otherwise.
- The documentation in `Lattice.scala` defines the contracts of the methods.
  `LatticeLaws` checks them exhaustively on small lattices.
- Add every new lattice class to `LatticeLawsTests`.
- Add a regression test for every bug that is fixed.
- Do not use `BitSet.subsetOf` in performance-critical code, it is slow in all
  Scala versions; use `BitSetOps.subsetOf`.
- Lattices with caches are not thread-safe. Tests have to construct them
  afresh for each property, since sbt can run tests in parallel.
- Follow the formatting of the surrounding code, including the licence header.

## Performance

Feasibility checks can be calls to a Horn solver, so the number of predicate
calls matters more than runtime. Changes meant to improve performance need
benchmark results from before and after the change, on the same machine:

    sbt "Test/runMain lattopt.bench.Benchmarks --csv old.csv"
    sbt "Test/runMain lattopt.bench.Benchmarks --compare old.csv"

- `calls` is reproducible for a given number of seeds.
- `ms` can vary by a factor of 2; ignore differences below a few milliseconds.
- Measure in the solver, not only in isolation: code that the JIT compiler
  optimises well in a small loop can be much slower in the solver.

## Workflow

- Work on a branch, with one topic per pull request. Do not push to `master`.
- State in the pull request what was tested, and what could not be tested.
- Discuss changes of public interfaces before implementing them.

## Open work

Remove entries once they are done or have been turned into GitHub issues.

1. `DependentProductLattice` calls `bFun` again for each query, so that a
   `cachedFilter` inside of `flatMap` loses its cache. In an experiment, an
   unbounded cache for `bFun` saved about 65% of the predicate calls on the
   `network` benchmark with `inner-cached`. To be decided: the size limit.
2. `for (x <- A; y <- B; if p(x, y)) yield ...` fails with an assertion error
   if `p` is false for some `x` and the bottom element of `B`, because
   `sanityCheck` rejects the inner lattice. To be decided: whether to allow an
   infeasible bottom only in `flatMap`, or for all filtered lattices.
3. `IntervalLattice` is unfinished:
   - `objectIterator` and `intermediate` are not implemented, and `pred` omits
     the bottom element for ranges with only one point.
   - It is not an `OptLattice`. `Algorithms.estimateIncomparableNum` will need
     a case for it.
   - Feasibility bounds (rules R1-R9 in the 2016 paper) are missing. The
     contract of `oneStepDifference` might be too strict for intervals.
   - The empty interval has one successor for each point of the range, which
     is too many for large ranges.
