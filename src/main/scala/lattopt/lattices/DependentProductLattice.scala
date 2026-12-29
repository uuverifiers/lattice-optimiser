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

import java.util.{LinkedHashMap => JLinkedHashMap, Map => JMap}

object DependentProductLattice {

  /**
   * The number of B-lattices that are kept by a dependent product. When the
   * limit is exceeded, the least recently used lattice is dropped.
   */
  private[lattopt] val BLatticeCacheSize = 65536

}

/**
 * Products in which the second component can depend on the first
 * component. This class is used to implement the <code>flatMap</code>
 * method. The lattices produced by <code>bFun</code> are cached, so that
 * caches inside of those lattices are preserved between queries;
 * <code>bFun</code> therefore has to be a function of its argument only.
 * Note that the class is not thread-safe.
 */
class DependentProductLattice[LabelA, LabelB, ScoreA, ScoreB,
                              A <: OptLattice[LabelA, ScoreA],
                              B <: OptLattice[LabelB, ScoreB]]
                             (val a : A, val bFun : LabelA => B)
      extends OptLattice[LabelB, (ScoreA, ScoreB)] {

  import DependentProductLattice.BLatticeCacheSize

  // has to be initialised before the first call to bLattice
  private val bLattices =
    new JLinkedHashMap[a.LatticeObject, B](16, 0.75f, true) {
      override def removeEldestEntry(e : JMap.Entry[a.LatticeObject, B]) =
        size > BLatticeCacheSize
    }

  /**
   * The B-lattice belonging to an A-object.
   */
  private def bLattice(x : a.LatticeObject) : B =
    bLattices get x match {
      case null => {
        val b = bFun(a.getLabel(x))
        bLattices.put(x, b)
        b
      }
      case b => b
    }

  /**
   * Depending on the chosen A-object, the B-object might have different
   * feasibility and label functions; but the underlying B-lattice needs to
   * have the same shape regardless of the A-object, and it needs to have
   * the same score order.
   */
  val bBaseLattice : Lattice[LabelB] = bLattice(a.bottom)
  val bScoreOrder : Ordering[ScoreB] = bLattice(a.bottom).scoreOrder
  type BBaseObject = bBaseLattice.LatticeObject

  type LatticeObject = (a.LatticeObject, BBaseObject)

  private def cB(x : Any) : BBaseObject =
    x.asInstanceOf[BBaseObject]
  private def cb(b : B)(x : Any) : b.LatticeObject =
    x.asInstanceOf[b.LatticeObject]

  override def toString =
    "" + a + ".flatMap(x => " + bBaseLattice + ")"

  protected override def sanityCheck : Unit = {
    super.sanityCheck
    assert(bBaseLattice.bottom == bLattice(a.top).bottom &&
           bBaseLattice.top    == bLattice(a.top).top)
  }

  def nodeCount : BigInt = a.nodeCount * bBaseLattice.nodeCount

  private[lattopt] override def isRelativelyComplemented : Boolean =
    a.isRelativelyComplemented && bBaseLattice.isRelativelyComplemented

  val top    = (a.top,    bBaseLattice.top)
  val bottom = (a.bottom, bBaseLattice.bottom)

  // normal partial order
  val latticeOrder = new PartialOrdering[LatticeObject] {
    def tryCompare(x: LatticeObject, y: LatticeObject) =
      for (c1 <- a.latticeOrder.tryCompare(x._1, y._1);
           c2 <- bBaseLattice.latticeOrder.tryCompare(x._2, y._2);
           if (c1 * c2 >= 0))
      yield (c1, c2) match {
        case (x, _) if (x > 0) => 1
        case (_, x) if (x > 0) => 1
        case (y, _) if (y < 0) => -1
        case (_, y) if (y < 0) => -1
        case _ => 0
      }
 
    def lteq(x: LatticeObject, y: LatticeObject) =
      a.latticeOrder.lteq(x._1, y._1) &&
      bBaseLattice.latticeOrder.lteq(x._2, y._2)
  }

  val scoreOrder = Ordering.Tuple2(a.scoreOrder, bScoreOrder)

  def meet(x: LatticeObject, y: LatticeObject): LatticeObject =
    (a.meet(x._1, y._1), bBaseLattice.meet(x._2, y._2))

  def join(x: LatticeObject, y: LatticeObject): LatticeObject =
    (a.join(x._1, y._1), bBaseLattice.join(x._2, y._2))
      
  // normal order
  def succ(x: LatticeObject): Iterator[LatticeObject] =
    (for (as <- a.succ(x._1)) yield (as, x._2)) ++ (
     for (bs <- bBaseLattice.succ(x._2)) yield (x._1, bs))

  def pred(x: LatticeObject): Iterator[LatticeObject] =
    (for (ap <- a.pred(x._1)) yield (ap, x._2)) ++ (
     for (bp <- bBaseLattice.pred(x._2)) yield (x._1, bp))

  def intermediate(lower : LatticeObject,
                   upper : LatticeObject,
                   position : Double)
                  (implicit randomData : RandomDataSource)
                : LatticeObject =
    (a.intermediate(lower._1, upper._1, position),
     bBaseLattice.intermediate(lower._2, upper._2, position))
     
  def isFeasible(x: LatticeObject) =
    a.isFeasible(x._1) && {
      val b = bLattice(x._1)
      b.isFeasible(cb(b)(x._2))
    }

  // TODO: improve
  def feasibleMax(x : LatticeObject) =
    (a feasibleMax x._1) match {
      case None =>
        None
      case Some(m1) => {
        val b = bLattice(m1)
        (b feasibleMax cb(b)(x._2)) match {
          case Some(m2) =>
            Some((m1, cB(m2)))
          case None if m1 != x._1 => {
            val b2 = bLattice(x._1)
            for (m2 <- b2 feasibleMax cb(b2)(x._2))
            yield (x._1, cB(m2))
          }
          case None =>
            None
        }
      }
    }
 
  def toScore(x : LatticeObject) = {
    val b = bLattice(x._1)
    (a.toScore(x._1), b.toScore(cb(b)(x._2)))
  }
    
  def getLabel(x : LatticeObject) = {
    val b = bLattice(x._1)
    b.getLabel(cb(b)(x._2))
  }

  def objectIterator : Iterator[LatticeObject] =
    for (x <- a.objectIterator; y <- bBaseLattice.objectIterator)
    yield (x, y)

  def feasibleObjectIterator : Iterator[LatticeObject] =
    for (x <- a.feasibleObjectIterator;
         y <- bLattice(x).feasibleObjectIterator)
    yield (x, cB(y))

  def oneStepDifference(lower : LatticeObject,
                        upper : LatticeObject) : Option[LatticeObject] =
    if (lower._1 == upper._1) {
      val b = bLattice(lower._1)
      for (x <- b.oneStepDifference(cb(b)(lower._2), cb(b)(upper._2)))
      yield (a.top, cB(x))
    } else if (lower._2 == upper._2) {
      for (x <- a.oneStepDifference(lower._1, upper._1))
      yield (x, bBaseLattice.top)
    } else {
      None
    }

  def incomparableFeasibleObjects(lowerBound : LatticeObject,
                                  comp : LatticeObject)
                                : Iterator[LatticeObject] =
    if (latticeOrder.lteq(comp, lowerBound)) {
      Iterator.empty
    } else if (latticeOrder.lteq(lowerBound, comp)) {

      /*
         Cover elements o such that
         o1 and c1 are incomparable || o2 and c2 are incomparable
       */
  
      val (lowerBound1, lowerBound2) = lowerBound
      val (comp1,       comp2)       = comp

      val b = bLattice(lowerBound1)

      val lowerBound2_b = cb(b)(lowerBound2)
      val comp2_b       = cb(b)(comp2)

      val incompLeft    = a.incomparableFeasibleObjects(lowerBound1, comp1)
      val incompRight   = b.incomparableFeasibleObjects(lowerBound2_b, comp2_b)

      /* (o1 < c1) && (o2 > c2) */
      val allIncompRight =
        if (a.latticeOrder.lt(lowerBound1, comp1)) {
          val rightSuccessors =
            b.join(lowerBound2_b, comp2_b) match {
              case `comp2_b` => b succ comp2_b
              case x         => Iterator single x
            }

          Util.minObjects(incompRight ++ (rightSuccessors filter b.isFeasible))(
                          b.latticeOrder)
        } else {
          incompRight
        }
  
      /* (o1 > c1) && (o2 < c2) */
      val allIncompLeft =
        if (bBaseLattice.latticeOrder.lt(lowerBound2, comp2)) {
          val leftSuccessors =
            a.join(lowerBound1, comp1) match {
              case `comp1` => a succ comp1
              case x       => Iterator single x
            }

          Util.minObjects(incompLeft ++ (leftSuccessors filter a.isFeasible))(
                          a.latticeOrder)
        } else {
          incompLeft
        }
  
      (for (x <- allIncompRight)
       yield (lowerBound1, cB(x))) ++
      (for (x <- allIncompLeft;
            b = bLattice(x);
            if b isFeasible cb(b)(lowerBound2))
       yield (x, lowerBound2))

    } else {
      Iterator single lowerBound
    }

  sanityCheck

}


