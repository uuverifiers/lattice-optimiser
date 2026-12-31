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

import lattopt.util.{BitSetOps, RandomDataSource}

import scala.collection.immutable.BitSet
import scala.collection.mutable.{BitSet => MBitSet}

object BitSetLattice {

  def apply(width : Int) : OptLattice[BitSet, Int] =
    new BitSetLattice(width)

  def inverted(width : Int) : OptLattice[BitSet, Int] = {
    val lat = new BitSetLattice(width)
    for (w <- lat) yield (w ^ lat.top)
  }

  /**
   * Construct a bit-set lattice in which the score of a set is the sum of the
   * scores of its elements. The width is the number of given scores, which
   * must not be negative.
   */
  def withScores[S](scores : Seq[S])
                   (implicit snum : Numeric[S]) : OptLattice[BitSet, S] = {
    val indexed = scores.toIndexedSeq
    BitSetLattice(indexed.size) withScore {
      bs => (for (ind <- bs.iterator) yield indexed(ind)).sum
    }
  }

  /**
   * Construct the product of bit-set lattices with the given widths. The score
   * is the total number of elements. Objects are represented as a single
   * bit-set, which is more efficient than <code>ProductLattice</code>, in
   * particular for products with many factors.
   */
  def product(widths : Seq[Int]) : OptLattice[IndexedSeq[BitSet], Int] = {
    require(widths forall (_ >= 0))
    BitSetLattice(widths.sum) map split(widths)
  }

  /**
   * Construct the product of bit-set lattices, as in <code>product</code>, in
   * which the score is the sum of the scores of all elements. There is one
   * sequence of scores for each factor, see <code>withScores</code>.
   */
  def productWithScores[S](scores : Seq[Seq[S]])
                          (implicit snum : Numeric[S])
                         : OptLattice[IndexedSeq[BitSet], S] =
    withScores(scores.flatten) map split(scores map (_.size))

  /**
   * Construct the product of inverted bit-set lattices. The score is the
   * negated sum of the costs of all elements, so that maximising the score
   * minimises the costs. There is one sequence of costs for each factor, which
   * also determines the width of the factor. The costs must not be negative.
   * Objects are represented as in <code>product</code>.
   */
  def invertedProductWithCosts[S](costs : Seq[Seq[S]])
                                 (implicit snum : Numeric[S])
                                : OptLattice[IndexedSeq[BitSet], S] = {
    val indexed     = costs.flatten.toIndexedSeq
    val baseLattice =
      inverted(indexed.size) withScore {
        bs => (for (ind <- bs.iterator) yield snum.negate(indexed(ind))).sum
      }
    baseLattice map split(costs map (_.size))
  }

  /** Split a bit-set into consecutive parts with the given widths */
  private def split(widths : Seq[Int]) : BitSet => IndexedSeq[BitSet] = {
    val ws      = widths.toArray
    val offsets = ws.scanLeft(0)(_ + _)

    bs => {
      val res = Vector.newBuilder[BitSet]
      var i   = 0
      while (i < ws.length) {
        res += BitSetOps.slice(bs, offsets(i), ws(i))
        i = i + 1
      }
      res.result()
    }
  }

}

object PowerSetLattice {
  def apply[A](elements : Seq[A]) : OptLattice[Set[A], Int] = {
    val indexed = elements.toIndexedSeq
    for (bs <- BitSetLattice(elements.size)) yield {
      (for (ind <- bs.iterator) yield indexed(ind)).toSet
    }
  }

  def withScores[A, S](elements : Seq[(A, S)])
                      (implicit snum : Numeric[S])
                     : OptLattice[Set[A], S] = {
    val indexed = (elements map (_._1)).toIndexedSeq
    for (bs <- BitSetLattice.withScores(elements map (_._2))) yield {
      (for (ind <- bs.iterator) yield indexed(ind)).toSet
    }
  }

  /**
   * Construct the product of the power-sets of the given sequences. The score
   * is the total number of elements. This is more efficient than
   * <code>ProductLattice</code>, see <code>BitSetLattice.product</code>.
   */
  def product[A](elements : Seq[Seq[A]]) : OptLattice[IndexedSeq[Set[A]], Int] =
    BitSetLattice.product(elements map (_.size)) map toSets(elements)

  /**
   * Construct the product of the power-sets of the given sequences, as in
   * <code>product</code>, in which the score is the sum of the scores of all
   * elements. The scores must not be negative.
   */
  def productWithScores[A, S](elements : Seq[Seq[(A, S)]])
                             (implicit snum : Numeric[S])
                            : OptLattice[IndexedSeq[Set[A]], S] =
    BitSetLattice.productWithScores(elements map (_ map (_._2))) map
      toSets(elements map (_ map (_._1)))

  private def toSets[A](elements : Seq[Seq[A]])
                      : IndexedSeq[BitSet] => IndexedSeq[Set[A]] = {
    val indexed = (elements map (_.toIndexedSeq)).toIndexedSeq

    bss => for ((bs, els) <- bss zip indexed) yield {
      (for (ind <- bs.iterator) yield els(ind)).toSet
    }
  }

  def inverted[A](elements : Seq[A]) : OptLattice[Set[A], Int] = {
    val indexed = elements.toIndexedSeq
    for (bs <- BitSetLattice.inverted(elements.size)) yield {
      (for (ind <- bs.iterator) yield indexed(ind)).toSet
    }
  }

  def invertedWithCosts[A, S](elements : Seq[(A, S)])
                             (implicit snum : Numeric[S])
                            : OptLattice[Set[A], S] = {
    val indexed =
      elements.toIndexedSeq
    val baseLattice =
      BitSetLattice.inverted(elements.size) withScore {
        bs => (for (ind <- bs.iterator) yield snum.negate(indexed(ind)._2)).sum
      }
    for (bs <- baseLattice) yield {
      (for (ind <- bs.iterator) yield indexed(ind)._1).toSet
    }
  }

  /**
   * Construct the product of the inverted power-sets of the given sequences,
   * in which the score is the negated sum of the costs of all elements. The
   * costs must not be negative. This is more efficient than
   * <code>ProductLattice</code>, see <code>BitSetLattice.product</code>.
   */
  def invertedProductWithCosts[A, S](elements : Seq[Seq[(A, S)]])
                                    (implicit snum : Numeric[S])
                                   : OptLattice[IndexedSeq[Set[A]], S] =
    BitSetLattice.invertedProductWithCosts(elements map (_ map (_._2))) map
      toSets(elements map (_ map (_._1)))

}

class BitSetLattice private (val width : Int) extends OptLattice[BitSet, Int] {
  type LatticeObject = BitSet

  val latticeOrder  = new PartialOrdering[BitSet] {
    def tryCompare(x: BitSet, y: BitSet) =
      (BitSetOps.subsetOf(x, y), BitSetOps.subsetOf(y, x)) match {
        case (true,  true)  => Some(0)
        case (false, true)  => Some(1)
        case (true,  false) => Some(-1)
        case (false, false) => None
      }
    def lteq(x: BitSet, y: BitSet) =
      BitSetOps.subsetOf(x, y)
  }

  val scoreOrder = Ordering.Int

  val top    = BitSet(0 until width : _*)
  val bottom = BitSet()

  def join(x: LatticeObject, y: LatticeObject): LatticeObject = x | y
  def meet(x: LatticeObject, y: LatticeObject): LatticeObject = x & y

  def succ (obj: LatticeObject) : Iterator[LatticeObject] =
    for (t <- (top -- obj).iterator) yield (obj + t)

  def pred(obj: LatticeObject) : Iterator[LatticeObject] =
    for (t <- obj.iterator) yield (obj - t)

  def intermediate(lower : LatticeObject,
                   upper : LatticeObject,
                   position : Double)
                  (implicit randomData : RandomDataSource)
                : LatticeObject = {
    val res = new MBitSet
    res ++= lower

    for (ind <- upper &~ lower)
      if (randomData.nextDouble <= position)
        res += ind

    BitSetOps.toImmutable(res)
  }

  def getLabel(x : LatticeObject) : BitSet = x

  def toScore(x : LatticeObject) : Int = x.size

  def isFeasible(x : LatticeObject) : Boolean = true

  def feasibleMax(x : LatticeObject) : Option[LatticeObject] = Some(top)

  def nodeCount : BigInt = BigInt(1) << width

  def oneStepDifference(lower : LatticeObject,
                        upper : LatticeObject) : Option[LatticeObject] = {
    val step = upper -- lower
    if (step.size == 1) Some(top ^ step) else None
  }

  /**
   * This only considers the largest element of <code>comps</code>, for which
   * the number of returned objects is minimal.
   */
  def notBelow(lowerBound : LatticeObject,
               comps : Seq[LatticeObject]) : Iterator[LatticeObject] =
    for (t <- (top &~ (comps maxBy (_.size))).iterator) yield (lowerBound + t)

  override def toString : String = "BitSetLattice(" + width + ")"

  def objectIterator : Iterator[LatticeObject] = new Iterator[BitSet] {
    private val cur = new MBitSet
    def hasNext = !cur(width)
    def next() = {
      val r = BitSetOps.toImmutable(cur)
      var n = 0
      while (cur(n)) {
        cur -= n
        n = n + 1
      }
      cur += n
      r
    }
  }

  def feasibleObjectIterator = objectIterator

  sanityCheck

}
