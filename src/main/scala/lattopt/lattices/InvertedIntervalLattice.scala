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

/**
 * Lattice of intervals, ordered by reverse inclusion. This lattice can be used
 * to search for minimal intervals. Objects and labels are the same as in the
 * <code>underlying</code> lattice; <code>bottom</code> is the largest interval,
 * and <code>top</code> is the empty interval. The score of an interval is its
 * rank in the lattice: the number of points of the range that it does not
 * contain, plus one for each direction in which it is bounded, if the lattice
 * contains infinite intervals. The empty interval has the maximum score.
 */
class InvertedIntervalLattice protected[lattices]
                              (_underlying : IntervalLattice)
  extends InvertedLattice[(Option[BigInt], Option[BigInt]), IntervalLattice](
                          _underlying)
  with    OptLattice[(Option[BigInt], Option[BigInt]), BigInt] {

  import IntervalLattice.fraction
  import underlying.{interval, isEmpty, minLower, maxUpper}

  override def toString = "Inverted(" + underlying + ")"

  val scoreOrder : Ordering[BigInt] = Ordering.BigInt

  def toScore(x : LatticeObject) : BigInt =
    underlying.toScore(underlying.top) - underlying.toScore(x)

  def isFeasible(x : LatticeObject) : Boolean = true

  def feasibleMax(x : LatticeObject) : Option[LatticeObject] = Some(top)

  def feasibleObjectIterator = objectIterator

  //////////////////////////////////////////////////////////////////////////////

  /**
   * Shrink <code>lower</code> on one randomly chosen side; this needs fewer
   * feasibility checks than shrinking on both sides at the same time. For
   * <code>position > 0.0</code>, the result is always above
   * <code>lower</code>, provided that <code>lower < upper</code>.
   */
  override def intermediate(lowerObj : LatticeObject,
                            upperObj : LatticeObject,
                            position : Double)
                           (implicit randomData : RandomDataSource)
                         : LatticeObject =
    if (position <= 0.0 || latticeOrder.lteq(upperObj, lowerObj)) {
      lowerObj
    } else if (position >= 1.0) {
      upperObj
    } else {
      val (a, b) = lowerObj

      // the largest possible steps; if upperObj is empty, then each of the
      // sides can be moved until no points are left
      val (lowerDist, upperDist) =
        if (isEmpty(upperObj))
          (b - a + 1, b - a + 1)
        else
          (upperObj._1 - a, b - upperObj._2)

      val lowerStep = fraction(lowerDist, position)
      val upperStep = fraction(upperDist, position)

      if (upperStep == 0 || (lowerStep > 0 && randomData.nextBoolean))
        interval(a + lowerStep, b)
      else
        interval(a, b - upperStep)
    }

  //////////////////////////////////////////////////////////////////////////////

  /**
   * If a limit of an interval cannot be moved by one step, then the intervals
   * above it contain the point at this limit; or they are unbounded, if the
   * limit is infinite. The result is the smallest interval with this property.
   */
  def oneStepDifference(lowerObj : LatticeObject,
                        upperObj : LatticeObject) : Option[LatticeObject] = {
    val (a, b) = lowerObj
    if (isEmpty(upperObj)) {
      // the empty interval is a successor of the intervals with one point
      if (a == b) Some(lowerObj) else None
    } else if (upperObj._1 == a + 1 && upperObj._2 == b) {
      Some(interval(a, a max underlying.lowerLimit))
    } else if (upperObj._1 == a && upperObj._2 == b - 1) {
      Some(interval(b min underlying.upperLimit, b))
    } else {
      None
    }
  }

  /**
   * The returned intervals do not contain any element of <code>comps</code>,
   * and they are the maximal intervals with this property.
   */
  def notBelow(lowerBound : LatticeObject,
               comps : Seq[LatticeObject]) : Iterator[LatticeObject] =
    if (comps exists (isEmpty _)) {
      // every interval contains the empty interval
      Iterator.empty
    } else {
      val cs = minimalIntervals(comps)
      val n  = cs.size

      // the lower limit has to exclude the first k elements of cs, and the
      // upper limit the other elements
      val candidates =
        for (k <- (0 to n).iterator;
             a = if (k == 0) lowerBound._1 else cs(k - 1)._1 + 1;
             b = if (k == n) lowerBound._2 else cs(k)._2 - 1;
             x = interval(a, b);
             if !isEmpty(x))
        yield x

      if (candidates.hasNext) candidates else Iterator single top
    }

  /**
   * The intervals that do not contain any of the other intervals, sorted by
   * their limits; both limits are strictly increasing. The given intervals
   * must not be empty.
   */
  private def minimalIntervals(xs : Seq[LatticeObject])
                             : IndexedSeq[LatticeObject] = {
    var res  = List[LatticeObject]()
    var minB = maxUpper + 1
    for (x <- xs sortBy { case (a, b) => (-a, b) })
      if (x._2 < minB) {
        res  = x :: res
        minB = x._2
      }
    res.toIndexedSeq
  }

  /**
   * Estimate the number of objects returned by
   * <code>incomparableFeasibleObjects</code> for the lower bound
   * <code>bottom</code>: an interval can exclude a non-empty interval on two
   * sides, but cannot exclude the empty interval.
   */
  private[lattopt] def estimateIncomparableNum(comp : LatticeObject) : Int =
    if (isEmpty(comp)) 0 else 2

  sanityCheck

}
