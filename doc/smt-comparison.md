# Comparison with optimising SMT solvers

Problems that can be handed to an optimising SMT solver are not the primary use
case of the library. The library is mostly designed for optimisation in the
presence of side conditions (predicates) that cannot easily be encoded as SMT-LIB
formulas, such as the solvability of a set of Horn clauses.

This document compares the library with two SMT solvers that support
optimisation, [OptiMathSAT](https://optimathsat.disi.unitn.it) and
[Z3](https://github.com/Z3Prover/z3), on problems that can be expressed directly
in SMT-LIB.

## Summary

- If the problem can be written in SMT-LIB and only one optimum is needed, an
  optimising SMT solver is the safer choice. The library is competitive for
  intervals, but slower for rectangles with many points and for larger
  independent sets.
- For a non-linear objective, the area of rectangles, the library with
  `filterObjectsWithBounds` was faster than both solvers, except for the problem
  with many points.
- For enumerating all maximal objects, the library was faster than both solvers
  on all problems, provided that the predicate explains its answers
  (`filterObjectsWithBounds`). With `cachedFilter`, it was faster on most of them.
- All predicates in this comparison are cheap. Predicates that are expensive or
  have no direct encoding, such as calls to a Horn solver, still have to be
  evaluated. A comparison with SMT solvers is not meaningful in this case, since
  the problems cannot be given to the solvers.

## Problems

All instances are random, with three instances per problem.

- **Intervals** `intervals-N-C`: finite intervals in the range `0, ..., N-1` that
  do not contain both numbers of any of `C` conflicts. The length is maximised.
- **Rectangles** `rectangles-N-P`: rectangles in an `N x N` grid that do not
  contain any of `P` points. The width is maximised first, then the height.
- **Rectangles with maximum area** `rectangles-area-N-P`: the same rectangles, but
  the area is maximised.
- **Independent sets** `indepset-N-E`: subsets of the `N` nodes of a graph with
  `E` edges that do not contain both ends of an edge. The sum of the node weights,
  which are between 1 and 5, is maximised.

## Configurations

- **cached:** `cachedFilter`. The library only sees a predicate that returns
  true or false.
- **greedy:** `filterObjectsWithBounds`. The predicate extends feasible objects
  greedily to maximal ones, and explains infeasible objects by a violated
  conflict or point. This is the fairer comparison, since the SMT solvers see the
  constraints as well.
- **OptiMathSAT** 1.7.4, with default options, but with the engine `maxres` for
  independent sets. The default engine did not solve the instances with 100 nodes
  within 10 s.
- **Z3** 5.5.0, with default options.

For the solvers, intervals and rectangles are encoded using integer variables for
the limits. Several goals are optimised lexicographically. The area of a rectangle
is a non-linear term, for which each solver is given the encoding that worked
better in a test with two instances (`100-20` and `1000-20`):

- OptiMathSAT gets a bit-vector encoding, which took less than 0.1 s. The integer
  encoding took 2 s to 3 s.
- Z3 gets the integer encoding, which took 1 s to 5 s. The bit-vector encoding was
  not solved within 40 s.

Independent sets are encoded using weighted soft constraints. Maximal objects are
enumerated as the Pareto optima when each upper limit is maximised and each lower
limit is minimised; this was not done for independent sets. The maximal rectangles do not
depend on the objective, and were enumerated only once.

## Results

Times in ms. The ranges show the fastest and the slowest of the three instances;
the time limit was 10 s, and "timeout" means that at least one instance was not
solved.

### One optimum

| Problem | cached | greedy | OptiMathSAT | Z3 |
| --- | ---: | ---: | ---: | ---: |
| `intervals-1000-10` | 0.19 - 0.36 | 0.05 - 0.10 | 5.2 - 5.6 | 9.4 - 13 |
| `intervals-1000-1000` | 10 - 12 | 3.1 - 3.7 | 34 - 54 | 58 - 63 |
| `intervals-1000000-10` | 0.33 - 0.63 | 0.01 - 0.03 | 5.1 - 5.4 | 9.6 - 11 |
| `intervals-1000000-1000` | 75 - 86 | 4.6 - 4.6 | 57 - 89 | 199 - 227 |
| `intervals-1000000000-10` | 0.97 - 1.5 | 0.02 - 0.03 | 5.0 - 5.4 | 10 - 12 |
| `intervals-1000000000-1000` | 148 - 169 | 4.3 - 5.6 | 52 - 105 | 185 - 259 |
| `rectangles-100-20` | 6.8 - 7.4 | 2.7 - 13 | 9.0 - 11 | 13 - 13 |
| `rectangles-1000-20` | 91 - 99 | 13 - 17 | 8.6 - 9.3 | 15 - 18 |
| `rectangles-1000-100` | 715 - 905 | 1650 - 1863 | 18 - 19 | 33 - 34 |
| `rectangles-1000000-20` | timeout | 14 - 18 | 8.4 - 9.3 | 15 - 18 |
| `rectangles-area-100-20` | 20 - 24 | 13 - 18 | 32 - 35 | 1086 - 7147 |
| `rectangles-area-1000-20` | 175 - 217 | 15 - 16 | 42 - 67 | 3100 - 3896 |
| `rectangles-area-1000-100` | 3554 - 4398 | 1769 - 1854 | 167 - 244 | timeout |
| `rectangles-area-1000000-20` | timeout | 15 - 18 | 206 - 317 | timeout |
| `indepset-16-24` | 0.33 - 1.9 | - | 6.4 - 7.1 | 11 - 12 |
| `indepset-30-60` | 157 - 608 | - | 9.5 - 11 | 12 - 14 |
| `indepset-50-100` | timeout | - | 17 - 19 | 13 - 16 |
| `indepset-100-200` | timeout | - | 63 - 66 | 26 - 29 |

### All maximal objects

| Problem | Objects | cached | greedy | OptiMathSAT | Z3 |
| --- | ---: | ---: | ---: | ---: | ---: |
| `intervals-1000-10` | 4 - 8 | 0.12 - 0.26 | 0.03 - 0.06 | 15 - 24 | 12 - 14 |
| `intervals-1000-1000` | 51 - 55 | 11 - 12 | 2.6 - 3.6 | 1422 - 1767 | 249 - 275 |
| `intervals-1000000-10` | 4 - 6 | 0.32 - 0.60 | 0.01 - 0.03 | 14 - 20 | 12 - 13 |
| `intervals-1000000-1000` | 53 - 58 | 76 - 87 | 4.0 - 6.3 | 2921 - 3432 | 593 - 732 |
| `intervals-1000000000-10` | 5 - 7 | 0.93 - 1.5 | 0.02 - 0.03 | 15 - 22 | 11 - 14 |
| `intervals-1000000000-1000` | 54 - 62 | 151 - 180 | 4.1 - 5.2 | 2782 - 3221 | 537 - 749 |
| `rectangles-100-20` | 106 - 111 | 31 - 35 | 11 - 13 | 814 - 936 | 166 - 185 |
| `rectangles-1000-20` | 122 - 134 | 194 - 248 | 15 - 16 | 1022 - 1183 | 254 - 283 |
| `rectangles-1000-100` | 877 - 895 | 5850 - 6263 | 1609 - 1904 | timeout | timeout |
| `rectangles-1000000-20` | 130 - 131 | timeout | 16 - 18 | 1035 - 1168 | 269 - 320 |

### Predicate calls

Mean number of predicate calls for finding one optimum, for the instances with the
fewest and the most calls:

| Problem | cached | greedy |
| --- | ---: | ---: |
| `intervals-1000-1000` | 965 - 1018 | 107 - 118 |
| `intervals-1000000-1000` | 3593 - 3991 | 113 - 122 |
| `intervals-1000000000-1000` | 7234 - 8021 | 116 - 130 |
| `rectangles-100-20` | 842 - 1126 | 78 - 136 |
| `rectangles-1000-20` | 10676 - 12750 | 146 - 160 |
| `rectangles-1000-100` | 33141 - 47900 | 984 - 1005 |
| `rectangles-area-100-20` | 2141 - 2493 | 132 - 138 |
| `rectangles-area-1000-20` | 19183 - 21656 | 146 - 160 |
| `rectangles-area-1000-100` | 99549 - 109723 | 984 - 1005 |
| `indepset-16-24` | 156 - 576 | - |
| `indepset-30-60` | 15163 - 46431 | - |

## Discussion

- **Size of the range.** With greedy bounds, the number of calls hardly depends
  on the range. With `cachedFilter` it grows with the range, and the largest
  rectangles are not solved within the time limit.
- **Optimisation with greedy bounds.** For most problems, finding one optimum
  takes about as long as enumerating all maximal objects. The predicate directly
  returns maximal objects, so that the search cannot stop early when the score
  gets too low. This is why `cachedFilter` is faster for finding one optimum of
  `rectangles-1000-100`, which has almost 900 maximal rectangles.
- **Area of rectangles.** The library only evaluates the score of objects, so that a
  non-linear objective makes no difference for greedy bounds. With `cachedFilter`,
  1.5 to 3 times as many calls are needed as for the lexicographic objective. Both
  solvers become much slower.
- **Independent sets.** The number of calls grows quickly with the number of
  nodes, whereas the solvers have dedicated algorithms for weighted soft
  constraints.

## Reproducing the results

The benchmarks are implemented in `lattopt.bench.SMTComparison`, which generates
the instances, runs the library and the solvers, and checks that all of them agree
on the value of the optimum and on the number of maximal objects.

1. Download OptiMathSAT 1.7.4 from its
   [website](https://optimathsat.disi.unitn.it/pages/download-js.html). It is
   available for research and evaluation purposes only; please check the licence.
2. Install Z3 5.5.0, for instance using `pip install z3-solver==5.5.0`, which also
   installs the binary `z3`.
3. Run the comparison, with absolute paths of the two binaries. This takes about
   17 minutes:

       sbt "Test/runMain lattopt.bench.SMTComparison --optimathsat /path/to/optimathsat --z3 /path/to/z3 --csv results.csv"

Solvers are skipped if no path is given. Further options:

| Option | Effect |
| --- | --- |
| `--only TEXT` | only run problems whose name contains the text, for instance `intervals` or `rectangles-1000-20/maximal` |
| `--seeds N` | number of runs of the library per instance, 5 by default |
| `--timeout SECONDS` | time limit for each run, 10 by default |
| `--csv FILE` | write the results for each instance to a file, including the number of predicate calls |
| `--smt-dir DIR` | write the instances to SMT-LIB files, in the format of OptiMathSAT |

The instances and the numbers of predicate calls are reproducible, the times are
not.

## Setup and limitations

- Measured on 31 December 2026 with the library as of commit `87b1c27`, Scala 2.11,
  and JDK 21, on a virtual machine with four cores of an Intel Xeon at 2.1 GHz.
  Intervals, rectangles, rectangles with maximum area, and independent sets were
  run one after the other in separate JVMs, using `--only`.
- For the library, the time of an instance is the median of five runs with
  different seeds, after a warm-up of the JVM. In a new JVM, the first runs are
  much slower.
- For the solvers, the time is the median of three runs, and includes starting the
  process, which takes about 3 ms for OptiMathSAT and 7 ms for Z3.
- The time limit for the library is only checked when the predicate is called.
- Apart from `maxres` and the encodings of the area, no solver options or
  alternative encodings were compared.
