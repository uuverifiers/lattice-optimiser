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

package lattopt.lattices

import lattopt.util.RandomDataSource

import java.math.{BigDecimal => JBigDecimal, RoundingMode}

object IntervalLattice {

  /**
   * Construct the lattice of the intervals with limits in the range
   * <code>lowerLimit, ..., upperLimit</code>, which has to contain at least
   * one point. The flag <code>infinite</code> tells whether the lattice also
   * contains the intervals that are unbounded in one or both directions.
   */
  def apply(lowerLimit : BigInt, upperLimit : BigInt,
            infinite : Boolean = true) =
    new IntervalLattice(lowerLimit, upperLimit, infinite)

  /** The numbers <code>start, start + step, ...</code> up to <code>end</code> */
  private def bigIterator(start: BigInt, end: BigInt, step: BigInt = 1) =
    Iterator.iterate(start)(_ + step).takeWhile(_ <= end)

  /** Randomly pick a number in the range <code>[0, bound)</code> */
  private def randomBelow(bound : BigInt)
                         (implicit randomData : RandomDataSource) : BigInt = {
    // use more bits than necessary, to pick all numbers equally often
    val chunks = bound.bitLength / 30 + 2
    val random = (0 until chunks).foldLeft(BigInt(0)) {
      case (r, _) => (r << 30) + randomData.nextInt(1 << 30)
    }
    (random * bound) >> (30 * chunks)
  }

  /** Compute <code>distance * position</code>, rounded up */
  private def fraction(distance : BigInt, position : Double) : BigInt =
    BigInt(new JBigDecimal(position)
             .multiply(new JBigDecimal(distance.bigInteger))
             .setScale(0, RoundingMode.CEILING).toBigInteger)

}

/**
 * Lattice of intervals, ordered by inclusion. Lattice objects are the pairs of
 * the lower and the upper limit; the numbers <code>lowerLimit - 1</code> and
 * <code>upperLimit + 1</code> next to the range represent the missing limits
 * of infinite intervals. In labels, missing limits are <code>None</code>.
 * <code>bottom</code> is the empty interval. The score of an interval is its
 * rank in the lattice: the number of points of the range that it contains,
 * plus one for each direction in which it is unbounded.
 */
class IntervalLattice protected (val lowerLimit : BigInt,
                                 val upperLimit : BigInt,
                                 val infinite : Boolean)
  extends OptLattice[(Option[BigInt], Option[BigInt]), BigInt] {

  import IntervalLattice.{bigIterator, fraction, randomBelow}

  require(lowerLimit <= upperLimit)

  type LatticeObject = (BigInt, BigInt)

  def isEmpty(x: LatticeObject) : Boolean = x._1 > x._2

  def isUniversal(x: LatticeObject) : Boolean =
    x._1 < lowerLimit && x._2 > upperLimit

  override def toString =
    "[" + lowerLimit + ", " + upperLimit + "]"

  /** The smallest lower limit, and the greatest upper limit of intervals */
  private val minLower = if (infinite) lowerLimit - 1 else lowerLimit
  private val maxUpper = if (infinite) upperLimit + 1 else upperLimit

  /**
   * The interval with the given limits, which is empty if it does not contain
   * any points of the range.
   */
  private def interval(a : BigInt, b : BigInt) : LatticeObject =
    if (a > b || a > upperLimit || b < lowerLimit) bottom else (a, b)

  val bottom : LatticeObject = (BigInt(1), BigInt(0))
  val top    : LatticeObject = interval(minLower, maxUpper)

  //////////////////////////////////////////////////////////////////////////////

  // normal partial order
  val latticeOrder = new PartialOrdering[LatticeObject] {
    def tryCompare(x: LatticeObject, y: LatticeObject) =
      (lteq(x, y), lteq(y, x)) match {
        case (true,  true)  => Some(0)
        case (false, true)  => Some(1)
        case (true,  false) => Some(-1)
        case (false, false) => None
      }

    def lteq(x: LatticeObject, y: LatticeObject) =
      isEmpty(x) ||
      (!isEmpty(y) && y._1 <= x._1 && x._2 <= y._2)
  }

  val scoreOrder : Ordering[BigInt] = Ordering.BigInt

  def getLabel(x: LatticeObject) : (Option[BigInt], Option[BigInt]) =
    if (isEmpty(x))
      (Some(x._1), Some(x._2))
    else
      (if (x._1 < lowerLimit) None else Some(x._1),
       if (x._2 > upperLimit) None else Some(x._2))

  def toScore(x : LatticeObject) : BigInt =
    if (isEmpty(x)) 0 else x._2 - x._1 + 1

  def isFeasible(x : LatticeObject) : Boolean = true

  def feasibleMax(x : LatticeObject) : Option[LatticeObject] = Some(top)

  def join(x: LatticeObject, y: LatticeObject): LatticeObject =
    if (isEmpty(x))
      y
    else if (isEmpty(y))
      x
    else
      interval(x._1 min y._1, x._2 max y._2)

  def meet(x: LatticeObject, y: LatticeObject): LatticeObject =
    if (isEmpty(x) || isEmpty(y))
      bottom
    else
      interval(x._1 max y._1, x._2 min y._2)

  def nodeCount: BigInt = {
    val points = upperLimit - lowerLimit + 1
    1 +                                    // empty interval
    points * (points + 1) / 2 +            // finite intervals
    (if (infinite) 2 * points + 1 else 0)  // infinite intervals
  }

  /** The interval extended by one step downwards, if that is possible */
  private def extendLower(x : LatticeObject) : Iterator[LatticeObject] =
    if (x._1 > minLower)
      Iterator single interval(x._1 - 1, x._2)
    else
      Iterator.empty

  /** The interval extended by one step upwards, if that is possible */
  private def extendUpper(x : LatticeObject) : Iterator[LatticeObject] =
    if (x._2 < maxUpper)
      Iterator single interval(x._1, x._2 + 1)
    else
      Iterator.empty

  def succ(x: LatticeObject): Iterator[LatticeObject] =
    if (isEmpty(x)) // successor of empty is ... [1,1], [2,2], ...
      for (i <- bigIterator(lowerLimit, upperLimit)) yield interval(i, i)
    else
      extendLower(x) ++ extendUpper(x)

  def pred(x: LatticeObject): Iterator[LatticeObject] =
    if (isEmpty(x))
      Iterator.empty
    else if (x._1 == x._2)
      Iterator single bottom
    else
      // (-infty, lowerLimit] and [upperLimit, infty) only have one predecessor
      (for (y <- Iterator(interval(x._1, x._2 - 1),
                          interval(x._1 + 1, x._2));
            if !isEmpty(y))
       yield y)

  def objectIterator : Iterator[LatticeObject] =
    Iterator(bottom) ++
    (for (a <- bigIterator(minLower, upperLimit);
          b <- bigIterator(a max lowerLimit, maxUpper))
     yield interval(a, b))

  def feasibleObjectIterator = objectIterator

  //////////////////////////////////////////////////////////////////////////////

  /**
   * Extend <code>lower</code> on one randomly chosen side; this needs fewer
   * feasibility checks than extending on both sides at the same time.
   * If <code>lower</code> is empty, start with a random point. For
   * <code>position > 0.0</code>, the result is always bigger than
   * <code>lower</code>, provided that <code>lower < upper</code>.
   */
  def intermediate(lowerObj : LatticeObject,
                   upperObj : LatticeObject,
                   position : Double)
                  (implicit randomData : RandomDataSource)
                : LatticeObject =
    if (position <= 0.0 || latticeOrder.lteq(upperObj, lowerObj)) {
      lowerObj
    } else if (position >= 1.0) {
      upperObj
    } else {
      val start =
        if (isEmpty(lowerObj)) {
          val a = upperObj._1 max lowerLimit
          val b = upperObj._2 min upperLimit
          val p = a + randomBelow(b - a + 1)
          interval(p, p)
        } else {
          lowerObj
        }

      val lowerStep = fraction(start._1 - upperObj._1, position)
      val upperStep = fraction(upperObj._2 - start._2, position)

      if (upperStep == 0 || (lowerStep > 0 && randomData.nextBoolean))
        interval(start._1 - lowerStep, start._2)
      else
        interval(start._1, start._2 + upperStep)
    }

  //////////////////////////////////////////////////////////////////////////////

  /**
   * This covers the rules R1-R9 in the FMCAD 2016 paper, for intervals that
   * are ordered by inclusion instead of reverse inclusion. If an interval
   * cannot be extended to <code>a</code>, then the intervals above it have
   * lower limit at least <code>a + 1</code>, and similarly for upper limits. If
   * a point is infeasible, then there is only a bound if the point is the
   * first or the last one of the range, since feasible intervals could
   * otherwise be on both sides of the point.
   */
  def oneStepDifference(lowerObj : LatticeObject,
                        upperObj : LatticeObject) : Option[LatticeObject] = {
    val (a, b) = upperObj
    if (isEmpty(lowerObj)) {
      if (a != b)
        None
      else if (a == lowerLimit)
        Some(interval(a + 1, maxUpper))
      else if (a == upperLimit)
        Some(interval(minLower, a - 1))
      else
        None
    } else if (a == lowerObj._1 - 1 && b == lowerObj._2) {
      Some(interval(lowerObj._1, maxUpper))
    } else if (a == lowerObj._1 && b == lowerObj._2 + 1) {
      Some(interval(minLower, lowerObj._2))
    } else {
      None
    }
  }

  def incomparableFeasibleObjects(lowerBound : LatticeObject,
                                  comp : LatticeObject)
                                : Iterator[LatticeObject] =
    if (latticeOrder.lteq(comp, lowerBound)) {
      Iterator.empty
    } else if (latticeOrder.lteq(lowerBound, comp)) {
      val (a, b) = comp

      if (isEmpty(lowerBound)) {
        // the points that are not in comp, and the infinite intervals that
        // are not above any such point
        (if (b == upperLimit && b < maxUpper && a < b)
           Iterator single interval(b, maxUpper) else Iterator.empty) ++
        (if (a == lowerLimit && a > minLower && a < b)
           Iterator single interval(minLower, a) else Iterator.empty) ++
        pointsOutside(a, b)
      } else {
        // an object not below comp has to exceed one of the limits of comp. It
        // is then above comp if it also includes the other limit
        (if (a > minLower && lowerBound._2 < b)
           Iterator single interval(a - 1, lowerBound._2)
         else
           Iterator.empty) ++
        (if (b < maxUpper && lowerBound._1 > a)
           Iterator single interval(lowerBound._1, b + 1)
         else
           Iterator.empty)
      }
    } else {
      Iterator single lowerBound
    }

  /**
   * Enumerate the intervals <code>[i, i]</code> for all points <code>i</code>
   * of the range that are not in <code>[a, b]</code>. The points are
   * enumerated in the order of a binary subdivision: the search will often
   * extend the points to some fixed limit, and in this order only
   * logarithmically many of the resulting intervals are not implied by
   * earlier ones, and require a call to a cached predicate.
   */
  private def pointsOutside(a : BigInt, b : BigInt) : Iterator[LatticeObject] = {
    val below = (a - lowerLimit) max 0
    val num   = below + ((upperLimit - b) max 0)

    // 0, followed by the odd multiples of 2^k, for decreasing k
    val indexes =
      bigIterator(0, (num - 1) min 0) ++
      (for (k <- Iterator.range((num - 1).bitLength - 1, -1, -1);
            i <- bigIterator(BigInt(1) << k, num - 1, BigInt(2) << k))
       yield i)

    for (i <- indexes) yield {
      val p = if (i < below) lowerLimit + i else b + 1 + (i - below)
      interval(p, p)
    }
  }

  /**
   * Estimate the number of objects returned by
   * <code>incomparableFeasibleObjects</code> for the lower bound
   * <code>bottom</code>.
   */
  private[lattopt] def estimateIncomparableNum(comp : LatticeObject) : Int = {
    val num = toScore(top) - toScore(comp)
    // avoid overflows when adding up the estimates in products
    (num min (Int.MaxValue >> 10)).toInt
  }

  sanityCheck

}
