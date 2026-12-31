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

object PredicateCache {
  def apply[A <: Lattice[_]]
           (_lattice : A)
           (pred : _lattice.LatticeObject => Either[_lattice.LatticeObject,
                                                    _lattice.LatticeObject]) =
    new PredicateCache[A, _lattice.LatticeObject](_lattice) {
      def predicate(obj : _lattice.LatticeObject) = pred(obj)
    }
}

/**
 * A class for caching the results of a monotonically increasing
 * predicate on some lattice. The class minimises the number of calls
 * to the <code>predicate</code> method by storing bounds on the
 * objects for which the predicate is true/false. Note that the class is not
 * thread-safe.
 */
abstract class PredicateCache[A <: Lattice[_], LObject]
                             (protected val lattice : A) {

  import lattice.{LatticeObject, latticeOrder}

  /**
   * Check whether the predicate is true or false for
   * <code>obj</code>.  If it is true, then return
   * <code>Right(obj2)</code> such that <code>obj2 <= obj</code>, and
   * the predicate evaluates to true for all objects that are at least
   * <code>obj2</code>. If the predicate is false for
   * <code>obj</code>, then return <code>Left(obj3)</code> such that
   * <code>obj <= obj3</code>, and the predicate evaluates to false
   * for all objects that are at most <code>obj3</code>.
   */
  def predicate(obj : LObject) : Either[LObject, LObject]

  private val trueBounds, falseBounds = new ArrayBuffer[LatticeObject]

  /**
   * Determine the value of the predicate for <code>obj</code>.
   */
  def apply(obj : LObject) : Boolean =
    upperFalseBound(obj).isEmpty

  /**
   * Determine the value of the predicate for <code>_obj</code>. If
   * the predicate evaluates to <code>false</code>, return some object
   * <code>y >= _obj</code> such that the predicate also evaluates to
   * false for <code>y</code>.
   */
  def upperFalseBound(_obj : LObject) : Option[LObject] = {
    val obj = _obj.asInstanceOf[LatticeObject]
    if (indexWhere(trueBounds)(latticeOrder.lteq(_, obj)) >= 0) {
      None
    } else {
      indexWhere(falseBounds)(latticeOrder.lteq(obj, _)) match {
        case -1 =>
          predicate(_obj) match {
            case Left(obj3) => {
              val _obj3 = obj3.asInstanceOf[LatticeObject]
              assert(latticeOrder.lteq(obj, _obj3))
              addBound(falseBounds, _obj3)(latticeOrder.lteq(_, _obj3))
              Some(obj3)
            }
            case Right(obj2) => {
              val _obj2 = obj2.asInstanceOf[LatticeObject]
              assert(latticeOrder.lteq(_obj2, obj))
              addBound(trueBounds, _obj2)(latticeOrder.lteq(_obj2, _))
              None
            }
          }
        case ind =>
          Some(falseBounds(ind).asInstanceOf[LObject])
      }
    }
  }

  private def indexWhere(bounds : ArrayBuffer[LatticeObject])
                        (p : LatticeObject => Boolean) : Int = {
    val n = bounds.size
    var i = 0
    while (i < n) {
      if (p(bounds(i)))
        return i
      i = i + 1
    }
    -1
  }

  /**
   * Add a new bound, and remove the existing bounds that are implied by
   * the new bound.
   */
  private def addBound(bounds : ArrayBuffer[LatticeObject],
                       newBound : LatticeObject)
                      (implied : LatticeObject => Boolean) : Unit = {
    var i, j = 0
    while (i < bounds.size) {
      if (!implied(bounds(i))) {
        bounds(j) = bounds(i)
        j = j + 1
      }
      i = i + 1
    }
    bounds.remove(j, bounds.size - j)
    bounds += newBound
  }

}
