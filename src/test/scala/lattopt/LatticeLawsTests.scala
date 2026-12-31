/**
 * Copyright (c) 2026 Philipp Ruemmer. All rights reserved.
 * 
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions are met:
 * 
 * * Redistributions of source code must retain the above copyright notice, this
 *   list of conditions and the following disclaimer.
 * 
 * * Redistributions in binary form must reproduce the above copyright notice,
 *   this list of conditions and the following disclaimer in the documentation
 *   and/or other materials provided with the distribution.
 * 
 * * Neither the name of the authors nor the names of their
 *   contributors may be used to endorse or promote products derived from
 *   this software without specific prior written permission.
 * 
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
 * AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 * IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
 * DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE
 * FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
 * DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
 * SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
 * CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
 * OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
 * OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

package lattopt;

import lattopt.lattices._
import lattopt.util.RandomDataSource

import org.scalacheck.{Prop, Properties}

import scala.collection.immutable.BitSet
import scala.util.Random

/**
 * Run the generic lattice laws on instances of all lattice classes.
 */
object LatticeLawsTests extends Properties("LatticeLaws") {

  import LatticeLaws._

  private def opt[L, S](name : String)(l : => OptLattice[L, S]) =
    include(optLaws(name, () => l))

  private def emptyOpt[L, S](name : String)(l : => OptLattice[L, S]) =
    include(optLaws(name, () => l, empty = true))

  /** Random downward-closed predicate: no conflict set is included */
  private def conflicts(seed : Int, width : Int, num : Int) : BitSet => Boolean = {
    val rand = new Random(seed)
    val sets =
      for (_ <- 0 until num)
      yield BitSet((for (_ <- 0 to rand.nextInt(3)) yield rand.nextInt(width)) : _*)
    bs => !(sets exists (_ subsetOf bs))
  }

  //////////////////////////////////////////////////////////////////////////////
  // Bit-sets and power-sets

  opt("BitSet(0)")   (BitSetLattice(0))
  opt("BitSet(1)")   (BitSetLattice(1))
  opt("BitSet(5)")   (BitSetLattice(5))
  opt("BitSet.inverted") (BitSetLattice.inverted(5))

  opt("PowerSet.withScores")(
    PowerSetLattice.withScores(List("a" -> 3, "b" -> 0, "c" -> 1, "d" -> 1)))
  opt("PowerSet.invertedWithCosts")(
    PowerSetLattice.invertedWithCosts(List("a" -> 3, "b" -> 0, "c" -> 1)))

  opt("withScore")  (BitSetLattice(5) withScore (_.sum))
  opt("mapScore")   (BitSetLattice(5) mapScore (_ / 2))
  opt("map")        (BitSetLattice(5) map (_.size))
  opt("BitSet.withScores") (BitSetLattice.withScores(List(3, 0, 1, 1)))

  //////////////////////////////////////////////////////////////////////////////
  // Filters

  for (seed <- 0 until 5) {
    def p = conflicts(seed, 5, 4)
    opt("filter" + seed)       (BitSetLattice(5) withScore (_.sum) filter p)
    opt("cachedFilter" + seed) (BitSetLattice(5) withScore (_.sum) cachedFilter p)
    opt("filterWithBounds" + seed) {
      (BitSetLattice(5) withScore (_.sum)).filterWithBounds {
        (bs, optFeasible, optInfeasible) =>
          if (p(bs)) optFeasible(p) else optInfeasible(x => !p(x))
      }
    }
    opt("nested filters" + seed)(
      BitSetLattice(5) cachedFilter p filter conflicts(seed + 100, 5, 2))
  }

  opt("filterObjects") {
    val l = BitSetLattice(5)
    l filterObjects { x => l.getLabel(x).size <= 2 }
  }

  // Lattices without feasible objects

  emptyOpt("empty filter")       (BitSetLattice(3) filter (_ => false))
  emptyOpt("empty cachedFilter") (BitSetLattice(3) cachedFilter (_ => false))
  emptyOpt("empty filterObjects")(BitSetLattice(3) filterObjects (_ => false))
  emptyOpt("empty filterWithBounds") {
    BitSetLattice(3) filterWithBounds {
      (_, _, optInfeasible) => optInfeasible(_ => true) }
  }
  emptyOpt("empty filter, relabelled and rescored")(
    BitSetLattice(3) filter (_ => false) map (_.size) withScore (x => x))
  emptyOpt("empty product")(
    BitSetLattice(2) * (BitSetLattice(2) filter (_ => false)))
  emptyOpt("empty dependent product")(
    for (x <- BitSetLattice(2); y <- BitSetLattice(2); if false) yield (x, y))

  //////////////////////////////////////////////////////////////////////////////
  // Products

  /** The chain <code>0 < 1 < ... < n - 1</code> */
  private def chain(n : Int) : OptLattice[Int, Int] = new OptLattice[Int, Int] {
    type LatticeObject = Int
    val latticeOrder = new PartialOrdering[Int] {
      def tryCompare(x : Int, y : Int) = Some(x compare y)
      def lteq(x : Int, y : Int)       = x <= y
    }
    val scoreOrder = Ordering.Int
    val top        = n - 1
    val bottom     = 0
    def join(x : Int, y : Int) = x max y
    def meet(x : Int, y : Int) = x min y
    def succ(x : Int) = Iterator(x + 1) filter (_ < n)
    def pred(x : Int) = Iterator(x - 1) filter (_ >= 0)
    def intermediate(lower : Int, upper : Int, position : Double)
                    (implicit randomData : RandomDataSource) =
      lower + ((upper - lower) * position).toInt
    def getLabel(x : Int)       = x
    def toScore(x : Int)        = x
    def isFeasible(x : Int)     = true
    def feasibleMax(x : Int)    = Some(top)
    def nodeCount               = BigInt(n)
    def objectIterator          = Iterator.range(0, n)
    def feasibleObjectIterator  = objectIterator
    def oneStepDifference(lower : Int, upper : Int) =
      if (upper == lower + 1) Some(lower) else None
    def notBelow(lowerBound : Int, comps : Seq[Int]) =
      Iterator(comps.max + 1) filter (_ < n)
  }

  /** Random predicate on pairs. Conflicts can also be only in the first
   *  component, so that there are inner lattices without feasible objects;
   *  but there is no empty conflict, the pair of empty sets is feasible */
  private def pairConflicts(seed : Int, num : Int) : (BitSet, BitSet) => Boolean = {
    val rand = new Random(seed)
    def randSet(size : Int) =
      BitSet((for (_ <- 0 until size) yield rand.nextInt(3)) : _*)
    val sets =
      for (_ <- 0 until num)
      yield {
        val s = randSet(rand.nextInt(3))
        (s, randSet(if (s.isEmpty) 1 + rand.nextInt(2) else rand.nextInt(3)))
      }
    (x, y) => !(sets exists { case (s, t) => (s subsetOf x) && (t subsetOf y) })
  }

  for (seed <- 0 until 5) {
    opt("product" + seed)(
      // the type arguments of * can currently not be inferred
      (BitSetLattice(3) filter conflicts(seed, 3, 2)) *
      (BitSetLattice(3) cachedFilter conflicts(seed + 50, 3, 2)))

    opt("dependent product" + seed) {
      val p = pairConflicts(seed, 4)
      for (x <- BitSetLattice(3); y <- BitSetLattice(3); if p(x, y))
      yield (x, y)
    }

    opt("dependent product, both filtered" + seed) {
      val p = pairConflicts(seed + 100, 3)
      (BitSetLattice(3) filter conflicts(seed + 50, 3, 1)) flatMap { x =>
        BitSetLattice(3) cachedFilter { y => p(x, y) }
      }
    }
  }

  opt("BitSet.product")       (BitSetLattice.product(List(2, 0, 1, 3)))
  opt("BitSet.product()")     (BitSetLattice.product(List()))
  opt("BitSet.product, filtered")(
    BitSetLattice.product(List(2, 2, 2)) cachedFilter { x =>
      !(x(0)(1) && x(2)(0)) && !(x(1)(0) && x(1)(1)) })
  opt("PowerSet.product")(
    PowerSetLattice.product(List(List("a", "b"), List(), List("a", "c", "d"))))

  opt("BitSet.productWithScores")(
    BitSetLattice.productWithScores(List(List(3, 0), List(), List(1, 1, 2))))
  opt("PowerSet.productWithScores")(
    PowerSetLattice.productWithScores(
      List(List("a" -> 3, "b" -> 0), List(), List("a" -> 1, "c" -> 1))))

  opt("BitSet.invertedProductWithCosts")(
    BitSetLattice.invertedProductWithCosts(
      List(List(3, 0), List(), List(1, 1, 2))))
  opt("BitSet.invertedProductWithCosts()")(
    BitSetLattice.invertedProductWithCosts(List[List[Int]]()))
  opt("BitSet.invertedProductWithCosts, filtered")(
    BitSetLattice.invertedProductWithCosts(
      List(List(3, 0), List(1, 2), List(1, 1))) cachedFilter { x =>
      (x(0)(1) || x(2)(0)) && (x(1)(0) || x(1)(1)) })
  opt("PowerSet.invertedProductWithCosts")(
    PowerSetLattice.invertedProductWithCosts(
      List(List("a" -> 3, "b" -> 0), List(), List("a" -> 1, "c" -> 1))))

  opt("n-ary product()")      (ProductLattice(List[OptLattice[BitSet, Int]]()))
  opt("n-ary product, 1 factor")(ProductLattice(List(BitSetLattice(3))))
  opt("n-ary product, 5 factors")(
    ProductLattice(List(1, 2, 0, 1, 2) map (BitSetLattice(_))))
  opt("n-ary product, filtered factors")(
    ProductLattice(for (seed <- 0 until 3)
                   yield (BitSetLattice(2) filter (_.size <= seed))))
  opt("n-ary product, labels are pairs")(
    ProductLattice(for (_ <- 0 until 3)
                   yield (BitSetLattice(1) * BitSetLattice(1) mapScore {
                            case (x, y) => 2*x + y })))
  opt("n-ary product, filtered")(
    ProductLattice(List.fill(3)(BitSetLattice(2))) cachedFilter {
      x => (x map (_.size)).sum <= 3 })

  // Products of lattices that are not bit-sets

  opt("chain")                (chain(4))
  opt("product of chains")    (chain(4) * chain(3))
  opt("product with a chain") (BitSetLattice(2) * chain(4))
  opt("dependent product of chains")(
    for (x <- chain(4); y <- chain(4); if x + y <= 4) yield (x, y))
  opt("dependent product, bit-sets and chain")(
    for (x <- BitSetLattice(3); y <- chain(4); if x.size + y <= 4) yield (x, y))
  opt("dependent product, chain and bit-sets")(
    chain(4) flatMap { x =>
      BitSetLattice(3) cachedFilter { y => x + y.size <= 4 } map { y => (x, y) } })
  opt("n-ary product of chains")(
    ProductLattice(List(chain(3), chain(2), chain(4))) cachedFilter {
      x => x.sum <= 4 })

  opt("dependent product, some inner lattices infeasible")(
    for (x <- BitSetLattice(3); y <- BitSetLattice(3);
         if x.size + y.size <= 2)
    yield (x, y))

  opt("dependent product, some inner lattices infeasible, cached")(
    BitSetLattice(3) flatMap { x =>
      BitSetLattice(3) cachedFilter { y => x.size + y.size <= 2 } map {
        y => (x, y) } })

  opt("nested dependent product, some inner lattices infeasible")(
    for (x <- BitSetLattice(2); y <- BitSetLattice(2); z <- BitSetLattice(2);
         if x.size + y.size + z.size <= 1)
    yield (x, y, z))

  opt("nested dependent product")(
    for (x <- BitSetLattice(2); y <- BitSetLattice(2); z <- BitSetLattice(2);
         if z.isEmpty || x.size + y.size + z.size <= 3)
    yield (x, y, z))

  //////////////////////////////////////////////////////////////////////////////
  // Lattices that are not OptLattices

  private def allObjects(l : Lattice[_]) : Seq[Any] = l.objectIterator.toSeq

  for ((name, laws) <- List(
         ("order", orderLaws[Lattice[BitSet]] _),
         ("intermediate", intermediateLaws[Lattice[BitSet]] _)))
    include(laws("InvertedLattice", () =>
      new InvertedLattice[BitSet, OptLattice[BitSet, Int]](BitSetLattice(4)))(
      allObjects _))

  //////////////////////////////////////////////////////////////////////////////
  // Intervals

  private type Interval = (Option[BigInt], Option[BigInt])

  /** Random downward-closed predicate: none of the random finite intervals
   *  is included */
  private def intervalConflicts(seed : Int, lower : Int, upper : Int, num : Int)
                              : Interval => Boolean = {
    val rand  = new Random(seed)
    def point = lower + rand.nextInt(upper - lower + 1)
    val pairs = for (_ <- 0 until num) yield (point, point)
    x => !(pairs exists { case (p, q) =>
             (x._1 forall (_ <= (p min q))) && (x._2 forall (_ >= (p max q))) })
  }

  for (infinite <- List(true, false)) {
    val suffix = if (infinite) "" else ", finite"

    for ((l, u) <- List((2, 2), (0, 0), (2, 3), (2, 5), (-2, 1), (-3, 4)))
      opt("IntervalLattice(" + l + "," + u + ")" + suffix)(
        IntervalLattice(l, u, infinite))

    for (seed <- 0 until 10) {
      def p = intervalConflicts(seed, -2, 4, 1 + seed % 4)
      opt("Intervals, filter" + seed + suffix)(
        IntervalLattice(-2, 4, infinite) filter p)
      opt("Intervals, cachedFilter" + seed + suffix)(
        IntervalLattice(-2, 4, infinite) cachedFilter p)
      opt("Intervals, filterWithBounds" + seed + suffix) {
        val l = IntervalLattice(-2, 4, infinite)
        l.filterWithBounds {
          (x, optFeasible, optInfeasible) =>
            if (p(x)) optFeasible(p) else optInfeasible(y => !p(y))
        }
      }
    }

    opt("Intervals, only bounded ones feasible" + suffix)(
      IntervalLattice(0, 4, infinite) filter { x =>
        x._1.isDefined && x._2.isDefined })
    opt("product of intervals" + suffix)(
      (IntervalLattice(0, 1, infinite) * IntervalLattice(3, 5, infinite))
        cachedFilter { case (x, y) =>
          intervalConflicts(1, 0, 1, 1)(x) || intervalConflicts(2, 3, 5, 2)(y) })
    opt("product of intervals and bit-sets" + suffix)(
      (IntervalLattice(0, 2, infinite) * BitSetLattice(2)) cachedFilter {
        case (x, y) => !y(0) || intervalConflicts(3, 0, 2, 2)(x) })
    opt("dependent product of bit-sets and intervals" + suffix)(
      for (x <- BitSetLattice(2); y <- IntervalLattice(0, 2, infinite);
           if intervalConflicts(x.size, 0, 2, x.size)(y))
      yield (x, y))
  }

  emptyOpt("Intervals, empty filter")(IntervalLattice(0, 3) filter (_ => false))

  //////////////////////////////////////////////////////////////////////////////
  // Inverted intervals

  /** Random predicate that is downward-closed for inverted intervals: the
   *  interval has to include one of the random intervals */
  private def intervalTargets(seed : Int, lower : Int, upper : Int, num : Int)
                            : Interval => Boolean = {
    val conflict = intervalConflicts(seed, lower, upper, num)
    x => !conflict(x)
  }

  for (infinite <- List(true, false)) {
    val suffix = if (infinite) "" else ", finite"

    for ((l, u) <- List((2, 2), (0, 0), (2, 3), (2, 5), (-2, 1), (-3, 4)))
      opt("IntervalLattice.inverted(" + l + "," + u + ")" + suffix)(
        IntervalLattice.inverted(l, u, infinite))

    for (seed <- 0 until 10) {
      def p = intervalTargets(seed, -2, 4, 1 + seed % 4)
      opt("Inverted intervals, filter" + seed + suffix)(
        IntervalLattice.inverted(-2, 4, infinite) filter p)
      opt("Inverted intervals, cachedFilter" + seed + suffix)(
        IntervalLattice.inverted(-2, 4, infinite) cachedFilter p)
      opt("Inverted intervals, filterWithBounds" + seed + suffix) {
        val l = IntervalLattice.inverted(-2, 4, infinite)
        l.filterWithBounds {
          (x, optFeasible, optInfeasible) =>
            if (p(x)) optFeasible(p) else optInfeasible(y => !p(y))
        }
      }
    }

    opt("product of inverted intervals" + suffix)(
      (IntervalLattice.inverted(0, 1, infinite) *
       IntervalLattice.inverted(3, 5, infinite)) cachedFilter {
        case (x, y) =>
          intervalTargets(1, 0, 1, 1)(x) || intervalTargets(2, 3, 5, 2)(y) })
    opt("product of inverted intervals and intervals" + suffix)(
      (IntervalLattice.inverted(0, 2, infinite) *
       IntervalLattice(0, 1, infinite)) cachedFilter {
        case (x, y) =>
          intervalTargets(1, 0, 2, 2)(x) || intervalConflicts(2, 0, 1, 1)(y) })
    opt("dependent product of bit-sets and inverted intervals" + suffix)(
      for (x <- BitSetLattice(2);
           y <- IntervalLattice.inverted(0, 2, infinite);
           if x.isEmpty || intervalTargets(x.size, 0, 2, 3 - x.size)(y))
      yield (x, y))
  }

  opt("Inverted intervals, only infinite ones feasible")(
    IntervalLattice.inverted(0, 4) filter { x =>
      x._1.isEmpty || x._2.isEmpty })

  emptyOpt("Inverted intervals, empty filter")(
    IntervalLattice.inverted(0, 3) filter (_ => false))

}
