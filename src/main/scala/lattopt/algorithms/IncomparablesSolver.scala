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

package lattopt.algorithms;

import lattopt.lattices._

import scala.collection.mutable.ArrayBuffer

object IncomparablesSolver {

  /**
   * Exhausted objects are only stored if at least this number of recursive
   * calls was needed to discover that no solution exists. Storing all objects
   * would be too slow for lattices in which many objects have to be
   * enumerated, for instance intervals with a big range.
   */
  private val MinSteps = 5

}

/**
 * Class to compute incomparable feasible objects in a lattice.
 */
class IncomparablesSolver[A <: OptLattice[_, _], LatticeObject]
                         (val lattice : A) {

  import IncomparablesSolver.MinSteps
  import lattice.{LatticeObject => LObject,
                  latticeOrder => order,
                  incomparableFeasibleObjects => incompFeasibles}

  /**
   * The constraints. Constraints that often lead to backtracking are moved to
   * the beginning of the buffer, and are then considered first.
   */
  private val comps   = new ArrayBuffer[LObject]
  private val btCount = new ArrayBuffer[Int]

  private var backtrackCount = 0

  /**
   * Objects <code>x</code> such that no feasible object <code>s &gt;= x</code>
   * is incomparable to all constraints. This remains the case when further
   * constraints are added, and does not depend on the lower bound of the
   * search, so that the objects can be kept between calls. The buffer
   * <code>useCount</code> tells how often each of the objects was used to stop
   * the search.
   */
  private val exhausted = new ArrayBuffer[LObject]
  private val useCount  = new ArrayBuffer[Int]

  /** Maximum number of exhausted objects that are stored, at least one */
  private[lattopt] def maxExhausted : Int = 100

  private var evictionCount = 0

  private var recursionCount = 0L

  /**
   * Add a constraint; subsequent calls to
   * <code>findIncomparableObject</code> will only return objects
   * that are incomparable to all objects added using this method.
   */
  def addConstraint(comp : LatticeObject) : Unit = {
    comps.insert(0, comp.asInstanceOf[LObject])
    btCount.insert(0, 0)
  }

  /**
   * Given a feasible element <code>lowerBound</code>, compute some
   * feasible object <code>s &gt;= lowerBound</code>
   * that is incomparable to all objects added using
   * <code>addConstraint</code>. Return <code>None</code> if no such object
   * exists.
   */
  def findIncomparableObject(lowerBound : LatticeObject)
                           : Option[LatticeObject] = {
    assert(lattice isFeasible lowerBound.asInstanceOf[LObject])
    solve(lowerBound.asInstanceOf[LObject]) map (_.asInstanceOf[LatticeObject])
  }

  /**
   * Recursively search for a feasible incomparable object. In each step, the
   * lower bound is replaced by objects that are not below the first
   * constraint that is violated.
   */
  private def solve(lowerBound : LObject) : Option[LObject] = {
    val startCount = recursionCount
    recursionCount = recursionCount + 1

    if (isExhausted(lowerBound)) {
      None
    } else {
      var res : Option[LObject] = None

      // Objects that are incomparable to a constraint can have successors
      // that are above the constraint, so that all constraints have to be
      // checked again. No solutions exist above such successors.
      if (!(comps exists (order.lteq(_, lowerBound)))) {
        val ind = comps indexWhere (order.lteq(lowerBound, _))
        if (ind < 0)
          return Some(lowerBound)

        val it = incompFeasibles(lowerBound, comps(ind))
        if (it.hasNext) {
          while (res.isEmpty && it.hasNext)
            res = solve(it.next())
        } else {
          backtrack(ind)
        }
      }

      if (res.isEmpty && recursionCount - startCount >= MinSteps)
        addExhausted(lowerBound)
      res
    }
  }

  /**
   * Record that the constraint with index <code>ind</code> has led to
   * backtracking, and move it before the constraints with smaller counts. This
   * is only done for constraints that cannot be satisfied at all, not if the
   * search failed later because of other constraints.
   */
  private def backtrack(ind : Int) : Unit = {
    val count = btCount(ind) + 1
    btCount(ind) = count

    var newInd = ind
    while (newInd > 0 && btCount(newInd - 1) <= count)
      newInd = newInd - 1

    if (newInd < ind) {
      val c = comps(ind)
      comps remove ind
      comps.insert(newInd, c)

      btCount remove ind
      btCount.insert(newInd, count)
    }

    backtrackCount = backtrackCount + 1
    if (backtrackCount % 100 == 0)
      for (i <- 0 until btCount.size)
        btCount(i) = btCount(i) / 2
  }

  //////////////////////////////////////////////////////////////////////////////

  private def isExhausted(obj : LObject) : Boolean = {
    val ind = exhausted indexWhere (order.lteq(_, obj))
    if (ind >= 0)
      useCount(ind) = useCount(ind) + 1
    ind >= 0
  }

  /**
   * Store an exhausted object. The object replaces the existing objects that
   * are implied by it, and inherits their counts. If there are too many
   * objects, then the one that was used least often is removed, or the oldest
   * one of those.
   */
  private def addExhausted(obj : LObject) : Unit = {
    var count = 0
    var i, j  = 0
    while (i < exhausted.size) {
      if (order.lteq(obj, exhausted(i))) {
        count = count + useCount(i)
      } else {
        exhausted(j) = exhausted(i)
        useCount(j)  = useCount(i)
        j = j + 1
      }
      i = i + 1
    }
    exhausted.remove(j, exhausted.size - j)
    useCount.remove(j, useCount.size - j)

    if (exhausted.size >= maxExhausted) {
      val ind = useCount indexOf useCount.min
      exhausted remove ind
      useCount remove ind

      evictionCount = evictionCount + 1
      if (evictionCount % 100 == 0)
        for (i <- 0 until useCount.size)
          useCount(i) = useCount(i) / 2
    }

    exhausted += obj
    useCount  += count
  }

}
