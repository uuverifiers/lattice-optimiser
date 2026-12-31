/**
 * Copyright (c) 2018-2026 Philipp Ruemmer, Hossein Hojjat. All rights reserved.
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
import lattopt.algorithms._
import lattopt.util.SeededRandomDataSource

import org.scalacheck.Properties

import scala.util.Random

object AlgorithmsTests extends Properties("Algorithms") {

  val lattice1 =
    for (bv1 <- BitSetLattice(4); bv2 <- BitSetLattice(6);
         if !bv1(0) || !bv2(0))
    yield (bv1, bv2, bv1.size + bv2.size)

  val lattice2 =
    for (bv1 <- BitSetLattice(16); bv2 <- BitSetLattice(32);
         if !bv1(0) || !bv2(0) || !bv2(5))
    yield (bv1, bv2, bv1.size + bv2.size)

  val lattice3 =
    for (bv1 <- BitSetLattice(20);
         if ((0 until 10) forall { ind => !bv1(2*ind) || !bv1(2*ind + 1) }))
    yield bv1

  val lattice4 =
    for (bv1 <- BitSetLattice(10);
         if ((0 until 5) forall { ind => !bv1(2*ind) || !bv1(2*ind + 1) }))
    yield bv1

  property("incomparableFeasibleObjects1") = {

    val it1 = lattice1 succ lattice1.bottom
    it1.next()
    it1.next()

    val lb = it1.next()

    val it2 = lattice1 succ lb
    it2.next()
    val comp1 = it2.next()
    it2.next()
    val comp2 = it2.next()
    val comps = List(comp1, comp2)

    val incomps =
      Algorithms.incomparableFeasibleObjects(lattice1)(lb, comps).toList

    correctIncomps(lattice1)(lb, comps, incomps)

  }

  property("incomparableFeasibleObjects2") = {

    val it1 = lattice1 succ lattice1.bottom
    it1.next()
    it1.next()

    val lb = it1.next()

    val comp1 = (lattice1 succ lb).next()
    val comp2 = (lattice1 succ comp1).next()
    val comps = List(comp1, comp2)

    val incomps =
      Algorithms.incomparableFeasibleObjects(lattice1)(lb, comps).toList

    correctIncomps(lattice1)(lb, comps, incomps)

  }

  property("maximize1") = {
    (0 until 10) forall { seed =>
      implicit val randomData = new SeededRandomDataSource(seed)

      val obj = (lattice2 succ lattice2.bottom).next()
      val maxObj = Algorithms.maximize(lattice2)(obj)
      val (bv1, bv2, size) = lattice2 getLabel maxObj

      (!bv1(0) || !bv2(0) || !bv2(5)) && size == 47
    }
  }

  property("optimize1") = {
    (0 until 3) forall { seed =>
      implicit val randomData = new SeededRandomDataSource(seed)

      val result =
        Algorithms.maximalFeasibleObjects(lattice2)(lattice2.bottom).toList

      result.size == 3 &&
      (result reduceLeft lattice2.join) == lattice2.top
    }
  }

  property("optimize2") = {
    (0 until 3) forall { seed =>
      implicit val randomData = new SeededRandomDataSource(seed)

      val latt = lattice1.withScore(_._3)
      val result = Algorithms.optimalFeasibleObjects(latt)(latt.bottom)

      result.size == 2 && (result forall { x => latt.toScore(x) == 9 }) &&
      (result reduceLeft latt.join) == latt.top
    }
  }

  property("optimize3") = {
    (0 until 3) forall { seed =>
      implicit val randomData = new SeededRandomDataSource(seed)

      val latt = lattice1.withScore(x => 2*x._1.size + x._2.size)
      val result = Algorithms.optimalFeasibleObjects(latt)(latt.bottom)

      result.size == 1 && (result forall { x => latt.toScore(x) == 13 })
    }
  }

  property("optimize4") = {
    (0 until 3) forall { seed =>
      implicit val randomData = new SeededRandomDataSource(seed)

      val latt = lattice4.withScore(x => x.sum)
      val result = Algorithms.optimalFeasibleObjects(latt)(latt.bottom)

      result.size == 1 && (result forall { x => latt.toScore(x) == 25 })
    }
  }

  /**
   * Lattice in which feasibility is expensive to check, together with a
   * counter for the predicate calls. The predicate is stopped when
   * <code>timeout</code> returns <code>true</code> for the number of calls.
   */
  private def countingLattice(cached : Boolean, timeout : Int => Boolean) = {
    var calls = 0
    val pred = (s : scala.collection.immutable.BitSet) => {
      calls = calls + 1
      if (timeout(calls))
        throw new SearchTimeout
      (0 until 4) forall { ind => !s(2*ind) || !s(2*ind + 1) }
    }
    val base    = BitSetLattice(8) withScore (_.toSeq.sum)
    val lattice = if (cached) base cachedFilter pred else base filter pred
    (lattice, () => calls)
  }

  // without timeouts, the search is the same as for optimalFeasibleObjects
  property("anytimeNoTimeout") =
    (for (cached <- List(false, true); seed <- 0 until 5) yield {
      val (latt1, calls1) = countingLattice(cached, _ => false)
      val (latt2, calls2) = countingLattice(cached, _ => false)

      val exp = {
        implicit val randomData = new SeededRandomDataSource(seed)
        Algorithms.optimalFeasibleObjects(latt1)(latt1.bottom)
      }
      val res = {
        implicit val randomData = new SeededRandomDataSource(seed)
        Algorithms.anytimeOptimalFeasibleObjects(latt2)(
                                                 latt2.bottom, () => false)
      }

      res.isOptimal && calls1() == calls2() &&
      (res.objects map (latt2 getLabel _)) == (exp map (latt1 getLabel _))
    }) forall (x => x)

  // Stop the search at every possible point, either using the checker or by
  // an exception thrown by the predicate, and check that the results are
  // feasible and only become better, and that the lattice can still be used.
  property("anytimeTimeout") =
    (for (cached <- List(false, true); inPredicate <- List(false, true);
          seed <- 0 until 5) yield {

      // the score, or None if there is no result, and the optimality flag
      def run(limit : Int) : (Option[Int], Boolean) = {
        implicit val randomData = new SeededRandomDataSource(seed)
        var enabled = true
        var checks  = 0

        val (latt, _) =
          countingLattice(cached, n => inPredicate && enabled && n > limit)
        val res =
          Algorithms.anytimeOptimalFeasibleObjects(latt)(
            latt.bottom,
            () => { checks = checks + 1; !inPredicate && checks > limit })
        enabled = false

        val scores = res.objects map (latt toScore _)
        assert(res.objects forall (latt isFeasible _))
        assert(scores.size <= 1)
        assert(scores.nonEmpty || (inPredicate && limit == 0))

        val opt = Algorithms.optimalFeasibleObjects(latt)(latt.bottom)
        assert((opt map (latt toScore _)) == Set(16))
        assert(!res.isOptimal || res.objects == opt)

        (scores.headOption, res.isOptimal)
      }

      val results = (Iterator from 0 map (run _)).takeWhile(!_._2).toList
      val scores  = results map (_._1 getOrElse -1)

      // the optimum is found before the search is finished
      (scores zip scores.tail forall { case (x, y) => x <= y }) &&
      scores.head <= 0 && scores.last == 16 &&
      (scores exists { x => x > 0 && x < 16 })
    }) forall (x => x)

  // Only the anytime version handles the exception
  property("timeoutException") = {
    implicit val randomData = new SeededRandomDataSource(1)
    val (latt, _) = countingLattice(true, _ > 5)
    try {
      Algorithms.optimalFeasibleObjects(latt)(latt.bottom)
      false
    } catch {
      case _ : SearchTimeout => true
    }
  }

  // The search without timeout would not terminate in reasonable time
  property("anytimeLongSearch") = {
    implicit val randomData = new SeededRandomDataSource(1)

    // there are 2^40 optimal objects
    val latt =
      BitSetLattice(80) withScore (_ => 0) cachedFilter {
        s => (0 until 40) forall { ind => !s(2*ind) || !s(2*ind + 1) } }
    val startTime = System.currentTimeMillis
    val res =
      Algorithms.anytimeOptimalFeasibleObjects(latt)(
        latt.bottom, () => System.currentTimeMillis - startTime > 200)

    !res.isOptimal && res.objects.nonEmpty &&
    (res.objects forall { x => (latt getLabel x).size == 40 }) &&
    System.currentTimeMillis - startTime < 5000
  }

  property("maxMeet1") = {
    (0 until 3) forall { seed =>
      implicit val randomData = new SeededRandomDataSource(seed)

      val result =
        Algorithms.maximalFeasibleObjectMeet(lattice2)(lattice2.bottom)
      val (bv1, bv2, size) = lattice2 getLabel result

      (!bv1(0) && !bv2(0) && !bv2(5)) && size == 45
    }
  }

  property("maxMeet2") = {
    implicit val randomData = new SeededRandomDataSource(123)

    val result =
      Algorithms.maximalFeasibleObjectMeet(lattice3)(lattice3.bottom)
    val bv1 = lattice3 getLabel result

    bv1.isEmpty
  }

  // [10, 10] is incomparable to [6, 8], but has to be extended to [4, 10] or
  // [10, 21] to exceed [5, 20]. The range is so big that the constraints are
  // not sorted by their size.
  property("incomparableFeasibleObjects3") = {
    implicit val randomData = new SeededRandomDataSource(1)

    val lattice = IntervalLattice(0, 10000000, false)
    val lb      = (BigInt(10), BigInt(10))
    val comps   = List((BigInt(6), BigInt(8)), (BigInt(5), BigInt(20)))
    val exp     = List((BigInt(10), BigInt(21)))

    Algorithms.incomparableFeasibleObjects(lattice)(lb, comps).toList == exp &&
    Algorithms.incomparableFeasibleObjectsRand(lattice)(lb, comps).toList == exp
  }

  /**
   * Check a property for all sequences of up to three constraints. This
   * includes cases in which an object is incomparable to one constraint, but
   * is extended to an object above it because of another constraint.
   */
  private def forallConstraints(lattice : OptLattice[_, _])
                               (p : List[lattice.LatticeObject] => Boolean)
                              : Boolean = {
    val objs = lattice.objectIterator.toList
    p(List()) &&
    (objs forall { x =>
       p(List(x)) &&
       (objs forall { y =>
          p(List(x, y)) && (objs forall { z => p(List(x, y, z)) }) }) })
  }

  private def smallLattices : List[OptLattice[_, _]] =
    List(BitSetLattice(4) filter { s => !(s(0) && s(3)) },
         IntervalLattice(0, 3) filter {
           x => !((x._1 forall (_ <= 1)) && (x._2 forall (_ >= 2))) },
         BitSetLattice(2) * BitSetLattice(2))

  property("IncomparablesSolver") =
    smallLattices forall { lattice =>
      forallConstraints(lattice) { comps =>
        correctSolver(lattice, 100)(comps)
      }
    }

  // more constraints, so that the solver backtracks and stores objects
  property("IncomparablesSolverRand") = {
    val lattice = BitSetLattice(7) filter {
                    s => !(s(0) && s(1)) && !(s(2) && s(3)) && !(s(4) && s(5)) }
    val objs    = lattice.objectIterator.toIndexedSeq

    (0 until 100) forall { seed =>
      val rand = new Random(seed)
      val comps = List.fill(15)(objs(rand nextInt objs.size))
      // with a small limit, stored objects have to be removed again
      correctSolver(lattice, 100)(comps) && correctSolver(lattice, 2)(comps)
    }
  }

  /**
   * Add the constraints one by one, and check the result of
   * <code>IncomparablesSolver</code> after each step. The solver stores at
   * most <code>limit</code> exhausted objects.
   */
  private def correctSolver(lattice : OptLattice[_, _], limit : Int)
                           (comps : List[lattice.LatticeObject]) : Boolean = {
    import lattice.latticeOrder.tryCompare
    val feasible = lattice.feasibleObjectIterator.toList
    val solver   =
      new IncomparablesSolver[OptLattice[_, _], lattice.LatticeObject](lattice) {
        override private[lattopt] def maxExhausted = limit
      }

    (1 to comps.size) forall { n =>
      solver addConstraint comps(n - 1)
      def incomparable(x : lattice.LatticeObject) =
        comps take n forall { y => tryCompare(x, y).isEmpty }

      (solver findIncomparableObject lattice.bottom) match {
        case Some(x) => (lattice isFeasible x) && incomparable(x)
        case None    => !(feasible exists incomparable)
      }
    }
  }

  def correctIncomps(lattice : OptLattice[_, _])
                    (lb : lattice.LatticeObject,
                     comps : Seq[lattice.LatticeObject],
                     incomps : Seq[lattice.LatticeObject]) = {

        (incomps forall {
           x =>
           lattice.latticeOrder.lteq(lb, x) &&
           (comps forall {
              y => lattice.latticeOrder.tryCompare(x, y).isEmpty }) &&
           lattice.isFeasible(x)
         }) && (
          lattice.feasibleObjectIterator forall {
            x =>
            !lattice.latticeOrder.lteq(lb, x) ||
            !(comps forall {
                y => lattice.latticeOrder.tryCompare(x, y).isEmpty }) ||
            (incomps exists { y => lattice.latticeOrder.lteq(y, x) })
          }
        )

  }

}
