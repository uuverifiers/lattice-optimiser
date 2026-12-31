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

import scala.util.control.NoStackTrace

/**
 * Exception to stop <code>Algorithms.anytimeOptimalFeasibleObjects</code>.
 * The exception can be thrown by the predicates that define the feasible
 * objects of a lattice, for instance when a solver runs into a timeout.
 */
class SearchTimeout extends RuntimeException("timeout") with NoStackTrace

/**
 * Result of <code>Algorithms.anytimeOptimalFeasibleObjects</code>. The flag
 * <code>isOptimal</code> tells whether the search was finished, and
 * <code>objects</code> are therefore exactly the optimal objects.
 */
case class AnytimeResult[LObject](objects : Set[LObject], isOptimal : Boolean)

/**
 * Lattice with the same objects as <code>underlying</code>, in which the
 * methods used during search throw <code>SearchTimeout</code> as soon as
 * <code>timeoutChecker</code> returns <code>true</code>.
 */
private[algorithms] class TimeoutLattice[
                            Label, Score, LObject]
                           (underlying1 : OptLattice[Label, Score] {
                                            type LatticeObject = LObject
                                          },
                            timeoutChecker : () => Boolean)
      extends SameTypeDelegatingOptLattice[
                Label, Score,
                OptLattice[Label, Score] { type LatticeObject = LObject }](
                underlying1) {

  private def checkTimeout() : Unit =
    if (timeoutChecker())
      throw new SearchTimeout

  override def isFeasible(x : LatticeObject) : Boolean = {
    checkTimeout()
    underlying.isFeasible(x)
  }

  override def feasibleMax(x : LatticeObject) : Option[LatticeObject] = {
    checkTimeout()
    underlying.feasibleMax(x)
  }

  // the solver can consider many objects without checking feasibility
  override def notBelow(lowerBound : LatticeObject,
                        comps : Seq[LatticeObject])
                      : Iterator[LatticeObject] = {
    checkTimeout()
    for (x <- underlying.notBelow(lowerBound, comps)) yield {
      checkTimeout()
      x
    }
  }

  override def toString : String =
    "Timeout(" + underlying.toString + ")"

}
