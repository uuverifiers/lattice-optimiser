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

import lattopt.util.{RandomDataSource, Util}

object ProductLattice {

  /**
   * Construct the product of any number of lattices. Objects are labelled
   * with the sequence of the labels of the factors, and the score is the sum
   * of the scores of the factors; the scores of the factors therefore have to
   * be ordered numerically.
   *
   * The product is represented as a balanced tree of binary products, which is
   * more efficient than applying <code>*</code> repeatedly. For products of
   * bit-sets or power-sets, <code>BitSetLattice.product</code> and
   * <code>PowerSetLattice.product</code> are more efficient.
   */
  def apply[Label, Score](factors : Seq[OptLattice[Label, Score]])
                         (implicit snum : Numeric[Score])
                        : OptLattice[IndexedSeq[Label], Score] =
    if (factors.isEmpty) {
      BitSetLattice(0) map (_ => IndexedSeq[Label]()) mapScore (_ => snum.zero)
    } else {
      val tree = balancedTree(factors.toIndexedSeq)
      new NAryProductLattice[Label, Score, OptLattice[_, _]](
                             tree, factors.size, snum)
    }

  /** Size of the left sub-tree of a balanced tree with n leaves */
  private[lattices] def leftSize(n : Int) : Int = n / 2

  private def balancedTree(factors : IndexedSeq[OptLattice[_, _]])
                         : OptLattice[_, _] =
    if (factors.size == 1) {
      factors.head
    } else {
      val (left, right) = factors splitAt leftSize(factors.size)
      binaryProduct(balancedTree(left), balancedTree(right))
    }

  private def binaryProduct[LabelA, ScoreA, LabelB, ScoreB]
                           (a : OptLattice[LabelA, ScoreA],
                            b : OptLattice[LabelB, ScoreB])
                          : OptLattice[_, _] =
    a * b

}

/**
 * Product of <code>size</code> lattices, given as a balanced tree of binary
 * products. This class translates the nested pairs that are the labels and
 * scores of the tree to sequences of labels, and to the sum of the scores.
 */
class NAryProductLattice[Label, Score, A <: OptLattice[_, _]] private[lattices]
                        (tree : A, val size : Int, snum : Numeric[Score])
      extends DelegatingOptLattice[IndexedSeq[Label], Score, A](tree) {

  import ProductLattice.leftSize

  val scoreOrder : Ordering[Score] = snum

  // labels can be pairs themselves, so that the number of leaves is needed to
  // recognise the leaves of the tree

  def getLabel(x : LatticeObject) : IndexedSeq[Label] = {
    val res = Vector.newBuilder[Label]
    def collect(label : Any, n : Int) : Unit =
      if (n == 1) {
        res += label.asInstanceOf[Label]
      } else {
        val (left, right) = label.asInstanceOf[(Any, Any)]
        collect(left, leftSize(n))
        collect(right, n - leftSize(n))
      }
    collect(underlying getLabel x, size)
    res.result
  }

  def toScore(x : LatticeObject) : Score = {
    def sum(score : Any, n : Int) : Score =
      if (n == 1) {
        score.asInstanceOf[Score]
      } else {
        val (left, right) = score.asInstanceOf[(Any, Any)]
        snum.plus(sum(left, leftSize(n)), sum(right, n - leftSize(n)))
      }
    sum(underlying toScore x, size)
  }

  override def toString : String =
    "NAryProduct(" + underlying + ")"

  sanityCheck

}

////////////////////////////////////////////////////////////////////////////////

class ProductLattice[LabelA, LabelB, ScoreA, ScoreB,
                     A <: OptLattice[LabelA, ScoreA],
                     B <: OptLattice[LabelB, ScoreB]]
                    (val a : A, val b : B)
                    extends OptLattice[(LabelA, LabelB), (ScoreA, ScoreB)] {
  type LatticeObject = (a.LatticeObject, b.LatticeObject)

  override def toString =
    "" + a + " * " + b

  def nodeCount : BigInt = a.nodeCount * b.nodeCount

  private[lattopt] override val isRelativelyComplemented : Boolean =
    a.isRelativelyComplemented && b.isRelativelyComplemented

  val top = (a.top, b.top)
  val bottom = (a.bottom, b.bottom)

  // normal partial order
  val latticeOrder = new PartialOrdering[LatticeObject] {
    def tryCompare(x: LatticeObject, y: LatticeObject) =
      for (c1 <- a.latticeOrder.tryCompare(x._1, y._1);
           c2 <- b.latticeOrder.tryCompare(x._2, y._2);
           if (c1 * c2 >= 0))
      yield (c1, c2) match {
        case (x, _) if (x > 0) => 1
        case (_, x) if (x > 0) => 1
        case (y, _) if (y < 0) => -1
        case (_, y) if (y < 0) => -1
        case _ => 0
      }
 
    def lteq(x: LatticeObject, y: LatticeObject) =
      a.latticeOrder.lteq(x._1, y._1) && b.latticeOrder.lteq(x._2, y._2)
  }

  val scoreOrder = Ordering.Tuple2(a.scoreOrder, b.scoreOrder)

  def meet(x: LatticeObject, y: LatticeObject): LatticeObject =
      (a.meet(x._1, y._1), b.meet(x._2, y._2))

  def join(x: LatticeObject, y: LatticeObject): LatticeObject =
      (a.join(x._1, y._1), b.join(x._2, y._2))
      
  def oneStepDifference(lower : LatticeObject,
                        upper : LatticeObject) : Option[LatticeObject] =
    if (lower._1 == upper._1)
      for (x <- b.oneStepDifference(lower._2, upper._2))
      yield (a.top, x)
    else if (lower._2 == upper._2)
      for (x <- a.oneStepDifference(lower._1, upper._1))
      yield (x, b.top)
    else
      None

  // normal order
  def succ(x: LatticeObject): Iterator[LatticeObject] =
    (for (as <- a.succ(x._1)) yield (as, x._2)) ++ (
     for (bs <- b.succ(x._2)) yield (x._1, bs))

  def pred(x: LatticeObject): Iterator[LatticeObject] =
    (for (ap <- a.pred(x._1)) yield (ap, x._2)) ++ (
     for (bp <- b.pred(x._2)) yield (x._1, bp))

  def intermediate(lower : LatticeObject,
                   upper : LatticeObject,
                   position : Double)
                  (implicit randomData : RandomDataSource)
                : LatticeObject =
    (a.intermediate(lower._1, upper._1, position),
     b.intermediate(lower._2, upper._2, position))
     
  def isFeasible(x: LatticeObject) =       
    a.isFeasible(x._1) && b.isFeasible(x._2)

  def feasibleMax(x : LatticeObject) =
    for (m1 <- a feasibleMax x._1;
         m2 <- b feasibleMax x._2)
    yield (m1, m2)
 
  def toScore(x : LatticeObject) =
    (a.toScore(x._1), b.toScore(x._2))
    
  def getLabel(x : LatticeObject) =
    (a.getLabel(x._1), b.getLabel(x._2)) 

  def objectIterator : Iterator[LatticeObject] =
    for (x <- a.objectIterator; y <- b.objectIterator) yield (x, y)

  def feasibleObjectIterator : Iterator[LatticeObject] =
    for (x <- a.feasibleObjectIterator; y <- b.feasibleObjectIterator)
    yield (x, y)

  //////////////////////////////////////////////////////////////////////////////

  /**
     For c = comp:

     o is comparable to c
     <=>
     !(o <= c) && !(o >= c)
     <=>
     !(o1 <= c1 && o2 <= c2) && !(o1 >= c1 && o2 >= c2)
     <=>
     (!(o1 <= c1) || !(o2 <= c2)) && (!(o1 >= c1) || !(o2 >= c2))

     <=>
     !(o1 <= c1) && !(o1 >= c1) ||
     !(o2 <= c2) && !(o2 >= c2) ||
     !(o1 <= c1) && !(o2 >= c2) ||
     !(o1 >= c1) && !(o2 <= c2)

     <=>
     o1 and c1 are incomparable ||
     o2 and c2 are incomparable ||
     !(o1 <= c1) && !(o2 >= c2) ||
     !(o1 >= c1) && !(o2 <= c2)

     <=>
     o1 and c1 are incomparable ||
     o2 and c2 are incomparable ||
     (o1 > c1) && (o2 < c2) ||
     (o1 < c1) && (o2 > c2)

   */
  def incomparableFeasibleObjects(lowerBound : LatticeObject,
                                  comp : LatticeObject)
                                : Iterator[LatticeObject] =
    if (latticeOrder.lteq(comp, lowerBound)) {
      Iterator.empty
    } else if (latticeOrder.lteq(lowerBound, comp)) {

      val (lowerBound1, lowerBound2) = lowerBound
      val (comp1,       comp2)       = comp

      // since lowerBound <= comp, this checks whether the components are equal
      val equalLeft  = a.latticeOrder.lteq(comp1, lowerBound1)
      val equalRight = b.latticeOrder.lteq(comp2, lowerBound2)

      /*
         Cover elements o such that
         o2 and c2 are incomparable || (o1 < c1) && (o2 > c2)
       */
      val allIncompRight =
        coverNotBelow[LabelB, ScoreB, B](b)(
                      lowerBound2, comp2, equalRight, !equalLeft)

      /*
         Cover elements o such that
         o1 and c1 are incomparable || (o1 > c1) && (o2 < c2)
       */
      val allIncompLeft =
        coverNotBelow[LabelA, ScoreA, A](a)(
                      lowerBound1, comp1, equalLeft, !equalRight)

      (for (x <- allIncompRight) yield (lowerBound1, x)) ++
      (for (x <- allIncompLeft)  yield (x, lowerBound2))

    } else {
      Iterator single lowerBound
    }

  /**
   * Given <code>lowerBound <= comp</code>, cover all feasible objects
   * <code>o >= lowerBound</code> of one of the components that are
   * incomparable to <code>comp</code>, and if <code>above</code> is set also
   * the feasible objects <code>o > comp</code>.
   */
  private def coverNotBelow[Label, Score, L <: OptLattice[Label, Score]]
                           (lattice : L)
                           (lowerBound : lattice.LatticeObject,
                            comp : lattice.LatticeObject,
                            equal : Boolean,
                            above : Boolean)
                         : Iterator[lattice.LatticeObject] = {
    def successors = (lattice succ comp) filter (lattice isFeasible _)

    if (equal) {
      // no object above lowerBound is incomparable to comp, and the
      // successors are incomparable to each other
      if (above) successors else Iterator.empty
    } else {
      val incomp = lattice.incomparableFeasibleObjects(lowerBound, comp)

      /*
         If the lattice is relatively complemented, then the objects
         o > comp are already covered by incomp: there is a c with
         meet(comp, c) == lowerBound and join(comp, c) == o. Since
         lowerBound < comp < o, this c is incomparable to comp, and it is
         feasible because of c <= o.
       */
      if (above && !lattice.isRelativelyComplemented)
        Util.minObjects(incomp ++ successors)(lattice.latticeOrder)
      else
        incomp
    }
  }

  sanityCheck

}


