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

}

/**
 * Lattice of intervals, ordered by inclusion. Intervals are represented by
 * their lower and upper limits, where <code>None</code> means that there is no
 * limit; <code>bottom</code> is the empty interval. The score of an interval
 * is its rank in the lattice: the number of points of the range that it
 * contains, plus one for each direction in which it is unbounded.
 */
class IntervalLattice protected (val lowerLimit : BigInt,
                                 val upperLimit : BigInt,
                                 val infinite : Boolean)
  extends OptLattice[(Option[BigInt], Option[BigInt]), BigInt] {

  require(lowerLimit <= upperLimit)

  type LatticeObject = (Option[BigInt], Option[BigInt])

  def isEmpty(x: LatticeObject) : Boolean = x match {
    case (Some(a), Some(b)) => a > b
    case _ => false
  }

  def isUniversal(x: LatticeObject) : Boolean = x match {
    case (None, None) => true
    case _ => false
  }

  override def toString =
    "[" + lowerLimit + ", " + upperLimit + "]"

  //////////////////////////////////////////////////////////////////////////////
  // In computations, the missing limits of infinite intervals are represented
  // by the numbers next to the range

  private val minLower = if (infinite) lowerLimit - 1 else lowerLimit
  private val maxUpper = if (infinite) upperLimit + 1 else upperLimit

  private def lower(x : LatticeObject) : BigInt = x._1 getOrElse minLower
  private def upper(x : LatticeObject) : BigInt = x._2 getOrElse maxUpper

  /**
   * The interval with the given limits, which is empty if it does not contain
   * any points of the range.
   */
  private def interval(a : BigInt, b : BigInt) : LatticeObject =
    if (a > b || a > upperLimit || b < lowerLimit)
      bottom
    else
      (if (a < lowerLimit) None else Some(a),
       if (b > upperLimit) None else Some(b))

  val bottom : LatticeObject = (Some(BigInt(1)), Some(BigInt(0)))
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
      (!isEmpty(y) && lower(y) <= lower(x) && upper(x) <= upper(y))
  }

  val scoreOrder : Ordering[BigInt] = Ordering.BigInt

  def getLabel(x: LatticeObject) = x

  def toScore(x : LatticeObject) : BigInt =
    if (isEmpty(x)) 0 else upper(x) - lower(x) + 1

  def isFeasible(x : LatticeObject) : Boolean = true

  def feasibleMax(x : LatticeObject) : Option[LatticeObject] = Some(top)

  def join(x: LatticeObject, y: LatticeObject): LatticeObject =
    if (isEmpty(x))
      y
    else if (isEmpty(y))
      x
    else
      interval(lower(x) min lower(y), upper(x) max upper(y))

  def meet(x: LatticeObject, y: LatticeObject): LatticeObject =
    if (isEmpty(x) || isEmpty(y))
      bottom
    else
      interval(lower(x) max lower(y), upper(x) min upper(y))

  def nodeCount: BigInt = {
    val points = upperLimit - lowerLimit + 1
    1 +                                    // empty interval
    points * (points + 1) / 2 +            // finite intervals
    (if (infinite) 2 * points + 1 else 0)  // infinite intervals
  }

  /** The numbers <code>start, start + step, ...</code> up to <code>end</code> */
  private def bigIterator(start: BigInt, end: BigInt, step: BigInt = 1) =
    Iterator.iterate(start)(_ + step).takeWhile(_ <= end)

  /** The interval extended by one step downwards, if that is possible */
  private def extendLower(x : LatticeObject) : Iterator[LatticeObject] =
    if (lower(x) > minLower)
      Iterator single interval(lower(x) - 1, upper(x))
    else
      Iterator.empty

  /** The interval extended by one step upwards, if that is possible */
  private def extendUpper(x : LatticeObject) : Iterator[LatticeObject] =
    if (upper(x) < maxUpper)
      Iterator single interval(lower(x), upper(x) + 1)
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
    else if (lower(x) == upper(x))
      Iterator single bottom
    else
      // (-infty, lowerLimit] and [upperLimit, infty) only have one predecessor
      (for (y <- Iterator(interval(lower(x), upper(x) - 1),
                          interval(lower(x) + 1, upper(x)));
            if !isEmpty(y))
       yield y)

  def objectIterator : Iterator[LatticeObject] =
    Iterator(bottom) ++
    (for (a <- bigIterator(minLower, upperLimit);
          b <- bigIterator(a max lowerLimit, maxUpper))
     yield interval(a, b))

  def feasibleObjectIterator = objectIterator

  //////////////////////////////////////////////////////////////////////////////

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
          val a = lower(upperObj) max lowerLimit
          val b = upper(upperObj) min upperLimit
          val p = a + randomBelow(b - a + 1)
          interval(p, p)
        } else {
          lowerObj
        }

      def step(distance : BigInt) : BigInt =
        BigInt(new JBigDecimal(position)
                 .multiply(new JBigDecimal(distance.bigInteger))
                 .setScale(0, RoundingMode.CEILING).toBigInteger)

      val lowerStep = step(lower(start) - lower(upperObj))
      val upperStep = step(upper(upperObj) - upper(start))

      if (upperStep == 0 || (lowerStep > 0 && randomData.nextBoolean))
        interval(lower(start) - lowerStep, upper(start))
      else
        interval(lower(start), upper(start) + upperStep)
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
    val (a, b) = (lower(upperObj), upper(upperObj))
    if (isEmpty(lowerObj)) {
      if (a != b)
        None
      else if (a == lowerLimit)
        Some(interval(a + 1, maxUpper))
      else if (a == upperLimit)
        Some(interval(minLower, a - 1))
      else
        None
    } else if (a == lower(lowerObj) - 1 && b == upper(lowerObj)) {
      Some(interval(lower(lowerObj), maxUpper))
    } else if (a == lower(lowerObj) && b == upper(lowerObj) + 1) {
      Some(interval(minLower, upper(lowerObj)))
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
      val (a, b) = (lower(comp), upper(comp))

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
        (if (a > minLower && upper(lowerBound) < b)
           Iterator single interval(a - 1, upper(lowerBound))
         else
           Iterator.empty) ++
        (if (b < maxUpper && lower(lowerBound) > a)
           Iterator single interval(lower(lowerBound), b + 1)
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
