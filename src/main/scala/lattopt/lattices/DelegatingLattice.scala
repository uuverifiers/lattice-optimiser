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

package lattopt.lattices;

import lattopt.algorithms.PredicateCache
import lattopt.util.RandomDataSource

abstract class DelegatingOptLattice[Label, Score, A <: OptLattice[_, _]]
                                   (val underlying : A)
         extends OptLattice[Label, Score] {

  type LatticeObject = underlying.LatticeObject

  val top : LatticeObject = underlying.top
  val bottom : LatticeObject = underlying.bottom

  val latticeOrder = underlying.latticeOrder

  def meet(x: LatticeObject, y: LatticeObject): LatticeObject =
    underlying.meet(x, y)

  def join(x: LatticeObject, y: LatticeObject): LatticeObject =
    underlying.join(x, y)

  def succ(x: LatticeObject): Iterator[LatticeObject] =
    underlying.succ(x)

  def pred(x: LatticeObject): Iterator[LatticeObject] =
    underlying.pred(x)

  def isFeasible(x : LatticeObject) : Boolean =
    underlying.isFeasible(x)

  def feasibleMax(x : LatticeObject) : Option[LatticeObject] =
    underlying.feasibleMax(x)

  def intermediate(lower : LatticeObject,
                   upper : LatticeObject,
                   position : Double)
                  (implicit randomData : RandomDataSource)
                : LatticeObject =
    underlying.intermediate(lower, upper, position)

  def nodeCount : BigInt = underlying.nodeCount

  private[lattopt] override def isRelativelyComplemented : Boolean =
    underlying.isRelativelyComplemented

  def oneStepDifference(feasible : LatticeObject,
                        infeasible : LatticeObject) : Option[LatticeObject] =
    underlying.oneStepDifference(feasible, infeasible)

  def incomparableFeasibleObjects(lowerBound : LatticeObject,
                                  comp : LatticeObject)
                                 : Iterator[LatticeObject] =
    underlying.incomparableFeasibleObjects(lowerBound, comp)

  def objectIterator : Iterator[LatticeObject] =
    underlying.objectIterator

  def feasibleObjectIterator : Iterator[LatticeObject] =
    underlying.feasibleObjectIterator

}

////////////////////////////////////////////////////////////////////////////////

class SameTypeDelegatingOptLattice[Label, Score, A <: OptLattice[Label, Score]]
                                  (underlying1 : A)
      extends DelegatingOptLattice[Label, Score, A](underlying1) {

  val scoreOrder = underlying.scoreOrder

  def getLabel(x : LatticeObject) : Label =
    underlying.getLabel(x)

  def toScore(x : LatticeObject) : Score =
    underlying.toScore(x)

}

////////////////////////////////////////////////////////////////////////////////

class RelabeledLattice[Label, Label1, Score, A <: OptLattice[Label, Score]]
                      (underlying1 : A, val mapping : Label => Label1)
      extends DelegatingOptLattice[Label1, Score, A](underlying1) {

  val scoreOrder = underlying.scoreOrder

  def getLabel(x : LatticeObject) : Label1 =
    mapping(underlying.getLabel(x))

  def toScore(x : LatticeObject) : Score =
    underlying.toScore(x)

  override def map[Label2](mapping1 : Label1 => Label2)
                         : OptLattice[Label2, Score] =
    new RelabeledLattice[Label, Label2, Score, A](
                         underlying,
                         mapping andThen mapping1)

  override def toString : String =
    "Relabeled(" + underlying.toString + ")"

  sanityCheck

}

////////////////////////////////////////////////////////////////////////////////

class ReScoredLattice[Label, Score, Score1, A <: OptLattice[Label, Score]]
                     (underlying1 : A,
                      val mapping : Label => Score1,
                      val scoreOrder : Ordering[Score1])
      extends DelegatingOptLattice[Label, Score1, A](underlying1) {

  def getLabel(x : LatticeObject) : Label =
    underlying.getLabel(x)

  def toScore(x : LatticeObject) : Score1 =
    mapping(underlying.getLabel(x))

  override def withScore[Score2](mapping : Label => Score2)
                                (implicit scoreOrder : Ordering[Score2])
                               : OptLattice[Label, Score2] =
    new ReScoredLattice[Label, Score, Score2, A](
                        underlying, mapping, scoreOrder)

  override def toString : String =
    "ReScored(" + underlying.toString + ")"

  sanityCheck

}

////////////////////////////////////////////////////////////////////////////////

class MapScoreLattice[Label, Score, Score1, A <: OptLattice[Label, Score]]
                     (underlying1 : A,
                      val mapping : Score => Score1,
                      val scoreOrder : Ordering[Score1])
      extends DelegatingOptLattice[Label, Score1, A](underlying1) {

  def getLabel(x : LatticeObject) : Label =
    underlying.getLabel(x)

  def toScore(x : LatticeObject) : Score1 =
    mapping(underlying.toScore(x))

  override def withScore[Score2](mapping : Label => Score2)
                                (implicit scoreOrder : Ordering[Score2])
                               : OptLattice[Label, Score2] =
    new ReScoredLattice[Label, Score, Score2, A](
                        underlying, mapping, scoreOrder)

  override def toString : String =
    "MapScore(" + underlying.toString + ")"

  sanityCheck

}

////////////////////////////////////////////////////////////////////////////////

class FilteredLattice[Label, Score, A <: OptLattice[Label, Score]]
                     (underlying1 : A, val pred : Label => Boolean)
      extends ObjectFilteredLattice[Label, Score, A](underlying1) {

  def filteringPred(x : LatticeObject) = pred(getLabel(x))

  sanityCheck

}

////////////////////////////////////////////////////////////////////////////////

abstract class ObjectFilteredLattice[Label, Score, A <: OptLattice[Label, Score]]
                                    (underlying1 : A)
         extends SameTypeDelegatingOptLattice[Label, Score, A](underlying1) {

  def filteringPred(x : LatticeObject) : Boolean

  override def isFeasible(x : LatticeObject) : Boolean =
    underlying.isFeasible(x) && filteringPred(x)

  override def feasibleMax(x : LatticeObject) : Option[LatticeObject] =
    underlying.feasibleMax(x) match {
      case None =>
        None
      case Some(y) =>
        if (filteringPred(y))
          Some(y)
        else if (x != y && filteringPred(x))
          Some(x)
        else
          None
    }

  override def incomparableFeasibleObjects(lowerBound : LatticeObject,
                                           comp : LatticeObject)
                                         : Iterator[LatticeObject] =
    underlying.incomparableFeasibleObjects(lowerBound, comp) filter filteringPred

  override def toString : String =
    "Filtered(" + underlying.toString + ")"

  override def feasibleObjectIterator : Iterator[LatticeObject] =
    underlying.feasibleObjectIterator filter filteringPred

}

////////////////////////////////////////////////////////////////////////////////

class CachedFilteredLattice[Label, Score, A <: OptLattice[Label, Score]]
                           (underlying1 : A, val pred : Label => Boolean)
      extends ObjectFilteredLattice[Label, Score, A](underlying1) {

  def filteringPred(x : LatticeObject) = !predCache(x)

  private val predCache =
    new PredicateCache[A, LatticeObject](underlying) {
      def predicate(obj : LatticeObject) : Either[LatticeObject, LatticeObject] = {
        val label = underlying.getLabel(obj)
        if (pred(label)) {
          // return false
          Left(obj)
        } else {
          // return true
          Right(obj)
        }
      }
    }

  override def feasibleMax(x : LatticeObject) : Option[LatticeObject] =
    underlying.feasibleMax(x) match {
      case None =>
        None
      case Some(y) =>
        predCache.upperFalseBound(x) match {
          case None =>
            None
          case Some(z) =>
            Some(meet(y, z))
        }
    }

  override def toString : String =
    "CachedFiltered(" + underlying.toString + ")"

  sanityCheck

}

////////////////////////////////////////////////////////////////////////////////

abstract class CachedFilteredLatticeWithBounds[
                            Label, Score, A <: OptLattice[Label, Score]]
                           (underlying1 : A)
      extends ObjectFilteredLattice[Label, Score, A](underlying1) {

  def filteringPredBounds(x : LatticeObject) : Either[LatticeObject, LatticeObject]

  def filteringPred(x : LatticeObject) = !predCache(x)

  private val predCache =
    new PredicateCache[A, LatticeObject](underlying) {
      def predicate(obj : LatticeObject) : Either[LatticeObject, LatticeObject] = {
        filteringPredBounds(obj) match {
          case Left(x)  => Left (x)
          case Right(x) => Right(x)
        }
      }
    }

  override def feasibleMax(x : LatticeObject) : Option[LatticeObject] =
    underlying.feasibleMax(x) match {
      case None =>
        None
      case Some(y) =>
        predCache.upperFalseBound(x) match {
          case None =>
            None
          case Some(z) =>
            Some(meet(y, z))
        }
    }

  override def toString : String =
    "CachedFilteredWithBounds(" + underlying.toString + ")"

}

////////////////////////////////////////////////////////////////////////////////

/**
 * Inverted lattice in which <code>top</code> and <code>bottom</code>
 * are swapped.
 */
class InvertedLattice[Label, A <: Lattice[Label]] (val underlying : A)
      extends Lattice[Label] {
  type LatticeObject = underlying.LatticeObject

  override val latticeOrder = new PartialOrdering[LatticeObject] {
    def tryCompare(x: LatticeObject, y: LatticeObject) =
      underlying.latticeOrder.tryCompare(y, x)
    def lteq(x: LatticeObject, y: LatticeObject) =
      underlying.latticeOrder.lteq(y, x)
  }

  override val top    = underlying.bottom
  override val bottom = underlying.top

  override def join(x: LatticeObject, y: LatticeObject): LatticeObject =
    underlying.meet(x, y)

  override def meet(x: LatticeObject, y: LatticeObject): LatticeObject =
    underlying.join(x, y)

  /** Compute the direct parents/successors of an object */
  override def succ(x: LatticeObject): Iterator[LatticeObject] =
    underlying.pred(x)

  /** Compute the direct children/predecessors of an object */
  override def pred(x: LatticeObject): Iterator[LatticeObject] =
    underlying.succ(x)

  def intermediate(lower : LatticeObject,
                   upper : LatticeObject,
                   position : Double)
                  (implicit randomData : RandomDataSource)
                : LatticeObject =
    underlying.intermediate(upper, lower, 1.0 - position)

  def nodeCount : BigInt = underlying.nodeCount

  private[lattopt] override def isRelativelyComplemented : Boolean =
    underlying.isRelativelyComplemented

  def getLabel(x : LatticeObject) : Label =
    underlying.getLabel(x)

  def objectIterator : Iterator[LatticeObject] =
    underlying.objectIterator

}
