# A library for optimization problems on lattices.



## Tests

Building the library requires sbt and JDK 17 or newer. `sbt testFull` runs all
tests. `LatticeLaws` contains exhaustive checks of the
contracts of `Lattice` and `OptLattice` and of the search algorithms; new
lattices should be added to `LatticeLawsTests`.

## Benchmarks

To evaluate an optimisation, record a baseline, apply the change, and compare:

    sbt "Test/runMain lattopt.bench.Benchmarks --csv old.csv"
    sbt "Test/runMain lattopt.bench.Benchmarks --compare old.csv"

The most important column is `calls`, the number of evaluations of the
feasibility predicate, which is reproducible. Runtimes of a few milliseconds
are too noisy to be compared. Use `--only TEXT` to select benchmarks.
