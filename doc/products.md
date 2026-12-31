# Performance of product lattices

This document summarises experiments with different representations of the
product of `k` bit-set lattices, in particular of products with many factors.

## Summary

- For products of bit-sets or power-sets, use `BitSetLattice.product` or
  `PowerSetLattice.product`. They store an object as one flat bit-set. This is
  the fastest representation for products with many factors.
- For products of other lattices, use `ProductLattice(factors)`. It builds a
  balanced tree of binary products, which is faster than `a * b * c * ...`.
- The representation has little influence on the number of evaluations of the
  feasibility predicate. It matters when the predicate is cheap; if
  feasibility checks are calls to a solver, the differences are negligible.

## Representations

`*` associates to the left, so that `a * b * c * d` is `((a * b) * c) * d`, a
tree of linear depth. Every operation on objects has to descend into this tree.

The following table shows the time in ms for enumerating all maximal objects,
using `cachedFilter`, when 64 bits are split into more and more factors. The
number of predicate calls is about 540 in all cases. *Old* is the
implementation before the optimisation of `incomparableFeasibleObjects`
described below. (Scala 2.11, median over five seeds.)

| Factors x width | `*`, old | `*` | `ProductLattice(...)` | `BitSetLattice.product` |
| --- | ---: | ---: | ---: | ---: |
| 2 x 32 | 2.1 | 1.3 | 1.3 | 1.1 |
| 4 x 16 | 3.4 | 1.9 | 1.8 | 1.2 |
| 8 x 8 | 5.2 | 3.7 | 2.6 | 1.2 |
| 16 x 4 | 14.1 | 6.2 | 3.5 | 1.3 |
| 32 x 2 | 36.8 | 15.8 | 7.6 | 1.4 |

Results with Scala 2.13 are similar. With `filter` instead of `cachedFilter`
the differences are smaller: `BitSetLattice.product` was about twice as fast as
`ProductLattice(...)` for 32 x 2, and there was no clear difference for 2 x 32.

**Topology.** Left-nested products were the slowest in nearly all experiments
with eight or more factors. Balanced and right-nested products had similar
runtimes after the optimisation, before it balanced products were faster.
`ProductLattice(...)` uses balanced trees, since their depth is logarithmic.

**Number of predicate calls.** All topologies visit the same objects in the
same order, and need exactly the same number of calls. `BitSetLattice.product`
enumerates incomparable objects starting with the first factor instead of the
last one, so that the number of calls can differ slightly in both directions.

## Incomparable objects

*This section describes an earlier implementation, for which the numbers in this
document were measured. It explains why successors had to be considered.
Products now implement `notBelow`, which covers all objects that are **not
below** the constraints, instead of the incomparable ones. A pair is not below
`(c1, c2)` if and only if one of its components is not below `c1` or `c2`,
respectively, so that the successors, `Util.minObjects`, and
`isRelativelyComplemented` are no longer needed.*

Given `lower <= comp`, `ProductLattice.incomparableFeasibleObjects` has to cover
all objects above `lower` that are incomparable to `comp`. This includes pairs
in which one component is greater than the one of `comp`, and the other component
is smaller. The previous implementation therefore added the successors of the
components of `comp`, checked whether they are feasible, and used
`Util.minObjects` to remove redundant ones, which needs a quadratic number of
comparisons.

The successors are often not needed at all. Suppose that
`lower2 < comp2 < o2` for objects of the second component, and that the
component is *relatively complemented*: there is some `c` with
`meet(comp2, c) == lower2` and `join(comp2, c) == o2`. Then `c` is
incomparable to `comp2`, and `c <= o2` implies that `c` is feasible if `o2` is.
This means that `o2` is already covered by the objects that are incomparable
to `comp2`.

Bit-set lattices are relatively complemented, and the property is preserved by
products, filters, and changes of labels and scores. It does not hold for
chains, for instance, for which the successors are still needed. The method
`isRelativelyComplemented` tells whether a lattice is known to have the
property.

Effect in the benchmarks, new relative to old, for products built with `*`:

| Benchmark | Calls | Time |
| --- | ---: | ---: |
| `product-2x32` | 1.00 | 0.47 - 0.69 |
| `product-12x2` | 1.00 | 0.40 - 0.47 |
| `product-12x5` | 1.00 | 0.67 - 0.82 |
| `filtered-factors-3x8`, `filter` | 0.49 - 0.56 | 0.43 - 0.49 |
| `filtered-factors-3x8`, `cachedFilter` | 1.00 | 0.44 - 0.47 |

The number of calls is reduced if the factors themselves have a filter, since
the redundant successors are no longer checked.

`DependentProductLattice` uses the same optimisation. The benchmarks `network-*`
contain dependent products of only two power-sets. If the inner lattices have a
filter, 1% to 20% fewer calls are needed; with `cachedFilter`, up to 3% fewer.
If the filter is applied to the product as a whole, the calls do not change.

## Order of the components

`ProductLattice` first enumerates the objects that differ in the last component.
Starting with the first component instead was evaluated on 30 random instances
each, with the products 2 x 8 and 12 x 2. The numbers are predicate calls when
starting with the first component, relative to the current order (geometric mean).

| Problem | 2 x 8, `filter` | 2 x 8, `cachedFilter` | 12 x 2, `filter` | 12 x 2, `cachedFilter` |
| --- | ---: | ---: | ---: | ---: |
| optimal objects, lexicographic score | 0.65 | 0.79 | 0.89 | 0.87 |
| optimal objects, sum of scores | 1.05 | 1.06 | - | - |
| all maximal objects | 1.08 | 1.08 | 1.23 | 1.02 |
| meet of the maximal objects | 1.26 | 1.01 | 1.34 | 1.05 |

This only helps for lexicographic scores, which are a special case. Scores of
products are more often sums, so the order was left unchanged.

## Setup and limitations

- The instances are random conflict graphs: some pairs of elements must not
  occur together. The predicate is almost free, so that the time is the
  overhead of the library.
- The benchmarks `product-*` and `filtered-factors-*` are part of
  `lattopt.bench.Benchmarks`. The first table and the comparison of component
  orders were computed with separate throwaway code.
- Times vary between runs, and small differences are not meaningful.
- Products constructed by long chains of `flatMap` were not evaluated.
