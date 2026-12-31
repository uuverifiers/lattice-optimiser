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

import lattopt.algorithms.Algorithms
import lattopt.lattices._
import lattopt.util.{RandomDataSource, SeededRandomDataSource}

import org.scalacheck.{Prop, Properties}

import scala.collection.immutable.BitSet

object ProductLatticeTests extends Properties("ProductLattice") {

  /** The objects that are only covered by successors of <code>comp</code>
   *  must not be checked for feasibility if there are other objects that
   *  cover them */
  property("no redundant feasibility checks") = Prop.delay {
    var checked = Set[BitSet]()
    val factor  = BitSetLattice(4) filter { x => checked = checked + x; true }
    val lattice = BitSetLattice(2) * factor

    import lattice.{getLabel, LatticeObject}
    val objects = lattice.objectIterator.toIndexedSeq
    def obj(x : BitSet, y : BitSet) : LatticeObject =
      (objects find { o => getLabel(o) == ((x, y)) }).get

    val lower = obj(BitSet(), BitSet())
    val comp  = obj(BitSet(0), BitSet(0, 1))
    checked   = Set()
    val res   =
      (lattice.incomparableFeasibleObjects(lower, comp) map getLabel).toSet

    res == Set((BitSet(), BitSet(2)), (BitSet(), BitSet(3)),
               (BitSet(1), BitSet())) &&
    checked == Set(BitSet(2), BitSet(3))
  }

  private val widths = List(3, 0, 1, 64, 2, 70)

  private def solve[S](lattice : OptLattice[IndexedSeq[BitSet], S]) = {
    implicit val randomData : RandomDataSource = new SeededRandomDataSource(1)
    val filtered = lattice cachedFilter { x =>
      !(x(0)(2) && x(3)(63)) && !(x(2)(0) && x(5)(69)) && !(x(4)(1) && x(5)(0))
    }
    (Algorithms.maximalFeasibleObjects(filtered)(filtered.bottom) map {
       x => (filtered getLabel x, filtered toScore x) }).toList
  }

  /** The representations of products have to agree, also for bit-sets with
   *  several machine words */
  property("n-ary products") = Prop.delay {
    val r1 = solve(ProductLattice(widths map (BitSetLattice(_))))
    val r2 = solve(BitSetLattice.product(widths))
    val r3 = solve(PowerSetLattice.product(widths map (0 until _)) map {
                     x => x map { s => BitSet(s.toSeq : _*) } })
    r1.size == 8 && r1.toSet.size == 8 &&
    r1.toSet == r2.toSet && r1.toSet == r3.toSet &&
    (r1 forall { case (x, score) => score == widths.sum - 3 })
  }

  /** Compare scores with the scores of the individual elements */
  property("n-ary products with scores") = Prop.delay {
    val scores = List(List(3, 0), List(), List(1, 5, 2))
    val names  = List("a", "b", "c")
    val bits   = BitSetLattice.productWithScores(scores)
    val sets   = PowerSetLattice.productWithScores(scores map (names zip _))
    val nary   = ProductLattice(scores map (BitSetLattice.withScores(_)))

    def expected(x : Seq[BitSet]) =
      (for ((bs, ss) <- x zip scores; n <- bs.toList) yield ss(n)).sum

    (bits.objectIterator forall { x =>
       bits.toScore(x) == expected(bits getLabel x) }) &&
    (nary.objectIterator forall { x =>
       nary.toScore(x) == expected(nary getLabel x) }) &&
    (sets.objectIterator forall { x =>
       sets.toScore(x) ==
         expected(sets.getLabel(x) map { s => BitSet((s map (names indexOf _)).toSeq : _*) })
     }) &&
    bits.iterator.toSet == nary.iterator.toSet &&
    sets.iterator.toSet.size == 32
  }

  /** Compare with products of the individual inverted lattices */
  property("n-ary inverted products with costs") = Prop.delay {
    val costs = List(List(3, 0), List(), List(1, 5, 2))
    val names = List("a", "b", "c")
    val pairs = costs map (names zip _)
    val bits  = BitSetLattice.invertedProductWithCosts(costs)
    val sets  = PowerSetLattice.invertedProductWithCosts(pairs)
    val nary  = ProductLattice(pairs map (PowerSetLattice.invertedWithCosts(_)))

    def toNames(x : IndexedSeq[BitSet]) : IndexedSeq[Set[String]] =
      x map { bs => (for (n <- bs.iterator) yield names(n)).toSet }
    def scored[S](l : OptLattice[IndexedSeq[Set[String]], S]) =
      (l.objectIterator map { x => (l getLabel x, l toScore x) }).toSet

    val expected = scored(nary)
    expected.size == 32 &&
    scored(sets) == expected && scored(bits map (toNames(_))) == expected &&
    bits.getLabel(bits.bottom) ==
      Vector(BitSet(0, 1), BitSet(), BitSet(0, 1, 2)) &&
    bits.toScore(bits.bottom) == -11 &&
    (bits.getLabel(bits.top) forall (_.isEmpty)) && bits.toScore(bits.top) == 0
  }

  /** Cheapest sets such that each element occurs in one of the components */
  property("optimisation in inverted products with costs") = Prop.delay {
    implicit val randomData : RandomDataSource = new SeededRandomDataSource(1)
    val lattice =
      PowerSetLattice.invertedProductWithCosts(
        List(List("a" -> 1, "b" -> 4, "c" -> 2),
             List("a" -> 3, "b" -> 1, "c" -> 2))) cachedFilter { x =>
        List("a", "b", "c") forall { n => x exists (_ contains n) }
      }
    val optimal = Algorithms.optimalFeasibleObjects(lattice)(lattice.bottom)
    (optimal map (lattice getLabel _)).toSet ==
      Set(Vector(Set("a", "c"), Set("b")), Vector(Set("a"), Set("b", "c"))) &&
    (optimal forall { x => lattice.toScore(x) == -4 })
  }

  /** <code>map</code>, <code>withScore</code>, and <code>mapScore</code> refer
   *  to the current labels and scores, regardless of their order */
  property("changing labels and scores") = Prop.delay {
    val l1 = BitSetLattice(3) map (_.sum) withScore (_ * 2) map (_ + 1)
    val l2 = l1 mapScore (_ + 5)
    val l3 = l2 withScore (_ * 10)
    (l1.getLabel(l1.top), l1.toScore(l1.top)) == ((4, 6)) &&
    (l2.getLabel(l2.top), l2.toScore(l2.top)) == ((4, 11)) &&
    (l3.getLabel(l3.top), l3.toScore(l3.top)) == ((4, 40))
  }

}
