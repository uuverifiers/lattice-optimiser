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

import lattopt.algorithms.Algorithms
import lattopt.util.SeededRandomDataSource

import org.scalacheck.Properties

object IntervalsTests extends Properties("Intervals") {
  property("Simple Interval([2,4])") = {

    val lattice1 = IntervalLattice(2,4)

    val xs = ((for (o <- lattice1.succ(lattice1.bottom);
                   o2 <- lattice1.succ(o))
    yield lattice1.getLabel(o2)).toList)

    xs == List((None,Some(2)), (Some(2),Some(3)), (Some(2),Some(3)), (Some(3),Some(4)), (Some(3),Some(4)), (Some(4),None))
  }

  property("objects") = {
    val none = None : Option[BigInt]
    (for ((l, u) <- List((2, 2), (2, 5), (-2, 1)); infinite <- List(true, false))
     yield {
       val points   = for (n <- l to u) yield Some(BigInt(n))
       val finite   =
         List((Some(BigInt(1)), Some(BigInt(0)))) ++
         (for (p <- points; q <- points; if p.get <= q.get) yield (p, q))
       val unbounded =
         List((none, none)) ++
         (for (p <- points; i <- List((p, none), (none, p))) yield i)
       val expected = if (infinite) finite ++ unbounded else finite
       val actual   = IntervalLattice(l, u, infinite).iterator.toList
       actual.size == expected.size && actual.toSet == expected.toSet
     }) forall (x => x)
  }

  // regression test: pred used to omit the empty interval
  property("pred for ranges with one point") = {
    val lattice = IntervalLattice(3, 3)
    lattice.pred((BigInt(3), BigInt(3))).toList == List(lattice.bottom)
  }

  // limits have to be found using few feasibility checks, also in big ranges
  property("maximize in big ranges") = {
    val limit = BigInt(10) pow 30
    val low   = -(BigInt(10) pow 20) - 7
    val high  = (BigInt(10) pow 25) + 13

    (for (seed <- 0 until 10; infinite <- List(true, false)) yield {
       implicit val randomData = new SeededRandomDataSource(seed)
       var calls = 0
       val lattice =
         IntervalLattice(-limit, limit, infinite) cachedFilter { x =>
           calls = calls + 1
           (x._1 exists (_ >= low)) && (x._2 exists (_ <= high))
         }
       val point = (BigInt(0), BigInt(0))
       val res   = Algorithms.maximize(lattice)(
                     point.asInstanceOf[lattice.LatticeObject])
       lattice.getLabel(res) == ((Some(low), Some(high))) && calls < 1500
     }) forall (x => x)
  }

  // the points in a feasible interval must not lead to one check each
  property("number of checks for maximal intervals") = {
    val size = 1000
    (for (seed <- 0 until 10) yield {
       implicit val randomData = new SeededRandomDataSource(seed)
       var calls = 0
       val lattice =
         IntervalLattice(0, size - 1, false) cachedFilter { x =>
           calls = calls + 1
           !(x._1.exists(_ < 500) && x._2.exists(_ >= 500))
         }
       val res =
         Algorithms.maximalFeasibleObjects(lattice)(lattice.bottom).toList
       res.size == 2 && calls < 200
     }) forall (x => x)
  }

  property("inverted: order and scores") = {
    val lattice = IntervalLattice.inverted(2, 4)
    val finite  = IntervalLattice.inverted(2, 4, false)
    lattice.getLabel(lattice.bottom) == ((None, None)) &&
    lattice.getLabel(lattice.top) == ((Some(1), Some(0))) &&
    lattice.toScore(lattice.bottom) == 0 &&
    lattice.toScore(lattice.top) == 5 &&
    (lattice.succ(lattice.bottom) map (lattice.getLabel(_))).toSet ==
      Set((None, Some(4)), (Some(2), None)) &&
    finite.getLabel(finite.bottom) == ((Some(2), Some(4))) &&
    finite.toScore(finite.top) == 3
  }

  // limits have to be found using few feasibility checks, also in big ranges
  property("inverted: maximize in big ranges") = {
    val limit = BigInt(10) pow 30
    val low   = -(BigInt(10) pow 20) - 7
    val high  = (BigInt(10) pow 25) + 13

    (for (seed <- 0 until 10; infinite <- List(true, false)) yield {
       implicit val randomData = new SeededRandomDataSource(seed)
       var calls = 0
       val lattice =
         IntervalLattice.inverted(-limit, limit, infinite) cachedFilter { x =>
           calls = calls + 1
           (x._1 forall (_ <= low)) && (x._2 forall (_ >= high))
         }
       val res = Algorithms.maximize(lattice)(lattice.bottom)
       lattice.getLabel(res) == ((Some(low), Some(high))) && calls < 1500
     }) forall (x => x)
  }

  property("inverted: shortest intervals in big ranges") = {
    val size    = BigInt(10) pow 6
    val targets = List[(BigInt, BigInt)]((100, 5000), (4000, 7000),
                                         (500000, 503000), (900000, 990000))
    (for (seed <- 0 until 10) yield {
       implicit val randomData = new SeededRandomDataSource(seed)
       var calls = 0
       val lattice =
         IntervalLattice.inverted(0, size) cachedFilter { x =>
           calls = calls + 1
           targets exists { case (a, b) =>
             (x._1 forall (_ <= a)) && (x._2 forall (_ >= b)) }
         }
       val maximal =
         Algorithms.maximalFeasibleObjects(lattice)(lattice.bottom).toList
       val optimal =
         Algorithms.optimalFeasibleObjects(lattice)(lattice.bottom)
       (maximal map (lattice.getLabel(_))).toSet ==
         (targets map { case (a, b) => (Some(a), Some(b)) }).toSet &&
       (optimal map (lattice.getLabel(_))) ==
         Set((Some(BigInt(4000)), Some(BigInt(7000))),
             (Some(BigInt(500000)), Some(BigInt(503000)))) &&
       calls < 1500
     }) forall (x => x)
  }
}
