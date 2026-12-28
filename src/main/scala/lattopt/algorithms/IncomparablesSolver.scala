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

/**
 * Class to compute incomparable feasible objects in a lattice.
 */
class IncomparablesSolver[A <: OptLattice[_, _], LatticeObject]
                         (val lattice : A) {

  import lattice.{LatticeObject => LObject,
                  latticeOrder => order,
                  incomparableFeasibleObjects => incompFeasibles}

  private var N       = 0
  private val comps   = new ArrayBuffer[LObject]
  private val btCount = new ArrayBuffer[Int]

  /**
   * Add a constraint; subsequent calls to
   * <code>findIncomparableobject</code> will only return objects
   * that are incomparable to all objects added using this method.
   */
  def addConstraint(comp : LatticeObject) : Unit = {
    comps.insert(0, comp.asInstanceOf[LObject])
    btCount.insert(0, 0)
    N = comps.size
  }

  /**
   * Given a feasible element <code>lowerBound</code>, compute some
   * feasible object <code>s &gt;= lowerBound</code>
   * that is <ol> <li> incomparable to all objects in
   * <code>comps</code>. Return <code>None</code> if no such object
   * exists.
   */
  def findIncomparableObject(lowerBound : LatticeObject)
                           : Option[LatticeObject] = {
    assert(lattice isFeasible lowerBound.asInstanceOf[LObject])
    recursionCount = 0
    backtrackCount = 0
    val res = solve(lowerBound.asInstanceOf[LObject], 0)

//    println("#recursions: " + recursionCount)
//    println(btCount.toList)

    res map (_.asInstanceOf[LatticeObject])
  }

  private var recursionCount = 0
  private var backtrackCount = 0

  private def incRecursionCount : Unit = {
    recursionCount = recursionCount + 1
  }

  private def incBacktrackCount : Unit = {
    backtrackCount = backtrackCount + 1
    if (backtrackCount % 100 == 0) {
      var i = 0
      while (i < N) {
        btCount(i) = btCount(i) / 2
        i = i + 1
      }
    }
  }

  /**
   * Recursively search for a feasible incomparable object. This function
   * will try to reorder the <code>comps, btCount</code> buffers dynamically
   * to have the objects that tend to be conflicting in the beginning of the
   * buffers.
   */
  private def solve(currentLowerBound : LObject, n : Int) : Option[LObject] = {
    incRecursionCount
    if (n == N) {
      Some(currentLowerBound)
    } else {
      val it = incompFeasibles(currentLowerBound, comps(n))
      if (it.hasNext) {
        var obj = it.next()
        var res = solve(obj, n + 1)
        while (res.isEmpty && it.hasNext) {
          obj = it.next()
          res = solve(obj, n + 1)
        }

        if (res.isEmpty) {
//          println("backtracking")

          var maxCount = btCount(n)
          var maxCountIndex = n

          var i = n + 1
          while (i < N) {
            val k = btCount(i)
            if (k > maxCount) {
              maxCount = k
              maxCountIndex = i
            }
            i = i + 1
          }

          if (maxCountIndex > n) {
//            println("reordering")

            val c = comps(maxCountIndex)
            comps remove maxCountIndex
            comps.insert(n, c)

            btCount remove maxCountIndex
            btCount.insert(n, maxCount)
          }
        }

        res
      } else {
        btCount(n) = btCount(n) + 1
        incBacktrackCount
        None
      }
    }
  }

}
