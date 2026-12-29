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

import lattopt.algorithms._
import lattopt.lattices._
import lattopt.util._

import scala.collection.immutable.BitSet

import org.scalacheck.Properties

object DependentProductLatticeTests extends Properties("DependentProductLattice") {

    val lattice1 =
      for (bv1 <- BitSetLattice(4); bv2 <- BitSetLattice(6);
           if !bv1(0) || !bv2(0))
      yield (bv1, bv2, bv1.size + bv2.size)

  property("Simple DependentProductLattice") = {
    lattice1.getLabel(lattice1.top)._3 == 10 &&
    lattice1.isFeasible(lattice1.bottom) &&
    !lattice1.isFeasible(lattice1.top) && {
      val lb = (lattice1 succ lattice1.bottom).next()
      (lattice1 succ lb) forall {
        comp =>
        val incomps = lattice1.incomparableFeasibleObjects(lb, comp).toList
        (incomps forall {
           x =>
           lattice1.latticeOrder.lteq(lb, x) &&
           lattice1.latticeOrder.tryCompare(comp, x).isEmpty &&
           lattice1.isFeasible(x) &&
           (incomps forall {
              y => x == y || lattice1.latticeOrder.tryCompare(x, y).isEmpty })
         }) && (
          lattice1.feasibleObjectIterator forall {
            x =>
            !lattice1.latticeOrder.lteq(lb, x) ||
            !lattice1.latticeOrder.tryCompare(comp, x).isEmpty ||
            (incomps exists { y => lattice1.latticeOrder.lteq(y, x) })
          }
        )
      }
    }
  }

  property("incomparables") = {
    val lb = (BitSet(), BitSet(0)).asInstanceOf[lattice1.LatticeObject]
    val comp = (BitSet(1, 2, 3),
                BitSet(0, 1, 2, 3, 4, 5)).asInstanceOf[lattice1.LatticeObject]

    val incomps = lattice1.incomparableFeasibleObjects(lb, comp).toList

    incomps.isEmpty
  }

  /** The objects that are only covered by successors of <code>comp</code>
   *  must not be checked for feasibility if there are other objects that
   *  cover them */
  property("no redundant feasibility checks") = {
    var checkedA = Set[BitSet]()
    var checkedB = Set[(BitSet, BitSet)]()

    val lattice =
      (BitSetLattice(3) filter { x => checkedA = checkedA + x; true }) flatMap {
        x => BitSetLattice(4) filter { y =>
               checkedB = checkedB + ((x, y)); true } map { y => (x, y) } }

    val lower = lattice.bottom
    val comp  =
      (BitSet(0), BitSet(0, 1)).asInstanceOf[lattice.LatticeObject]
    checkedA  = Set()
    checkedB  = Set()
    val res   =
      (lattice.incomparableFeasibleObjects(lower, comp) map (
         lattice getLabel _)).toSet

    res == Set((BitSet(), BitSet(2)), (BitSet(), BitSet(3)),
               (BitSet(1), BitSet()), (BitSet(2), BitSet())) &&
    checkedA == Set(BitSet(1), BitSet(2)) && checkedB == res
  }

  //////////////////////////////////////////////////////////////////////////////
  // Caching of the inner lattices

  /** Dependent product with a cached inner filter; the given functions are
   *  called for every evaluation of <code>bFun</code> and of the predicate */
  private def cachedInner(widthA : Int, widthB : Int)
                         (onBFun : BitSet => Unit)
                         (onPred : (BitSet, BitSet) => Unit) =
    BitSetLattice(widthA) flatMap { x =>
      onBFun(x)
      BitSetLattice(widthB) cachedFilter { y =>
        onPred(x, y)
        (x & y).size <= 1
      } map { y => (x, y) }
    }

  property("inner caches are preserved between queries") = {
    var evaluated = List[(BitSet, BitSet)]()
    val lattice = cachedInner(4, 4)(_ => ()) {
      (x, y) => evaluated = (x, y) :: evaluated }

    def query = lattice.objectIterator.toList map {
      x => (lattice.isFeasible(x), lattice.feasibleMax(x).isDefined) }

    val first = query
    val num   = evaluated.size

    query == first && evaluated.size == num &&
    evaluated.distinct.size == evaluated.size
  }

  property("search does not repeat inner predicate calls") = {
    implicit val randomData = new SeededRandomDataSource(1)
    var evaluated = List[(BitSet, BitSet)]()
    val lattice = cachedInner(4, 4)(_ => ()) {
      (x, y) => evaluated = (x, y) :: evaluated }

    !Algorithms.maximalFeasibleObjects(lattice)(lattice.bottom).isEmpty &&
    evaluated.distinct.size == evaluated.size
  }

  property("dropping inner lattices") = {
    val limit = DependentProductLattice.BLatticeCacheSize
    val width = (Iterator from 1 find { n => (1 << n) > limit }).get
    var bFuns = 0
    val lattice = cachedInner(width, 2)(_ => bFuns = bFuns + 1)((_, _) => ())

    def correct = lattice.objectIterator forall { obj =>
      val (x, y) = lattice getLabel obj
      lattice.isFeasible(obj) == ((x & y).size <= 1)
    }

    correct && {
      // the lattice belonging to the first A-object has been dropped
      val before = bFuns
      lattice isFeasible lattice.objectIterator.next()
      bFuns == before + 1
    } && correct
  }

  //////////////////////////////////////////////////////////////////////////////
  // Inner lattices without feasible objects

  property("condition is false for the inner bottom element") = {
    implicit val randomData = new SeededRandomDataSource(1)

    val inner =
      for (x <- BitSetLattice(4); y <- BitSetLattice(6);
           if x.size + y.size <= 3)
      yield (x, y)
    val outer =
      (for (x <- BitSetLattice(4); y <- BitSetLattice(6))
       yield (x, y)) filter { case (x, y) => x.size + y.size <= 3 }

    def maximal(l : OptLattice[(BitSet, BitSet), (Int, Int)]) =
      (Algorithms.maximalFeasibleObjects(l)(l.bottom) map (
         l getLabel _)).toSet

    inner.feasibleIterator.toSet == outer.feasibleIterator.toSet &&
    maximal(inner) == maximal(outer)
  }

}
