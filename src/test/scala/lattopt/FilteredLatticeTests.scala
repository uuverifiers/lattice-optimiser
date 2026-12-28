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

package lattopt;

import lattopt.lattices._
import lattopt.algorithms._
import lattopt.util.SeededRandomDataSource

import org.scalacheck.Properties

import scala.collection.immutable.BitSet

object FilteredLatticeTests extends Properties("FilteredLattice") {

  val baseLatt = BitSetLattice(40)

  // Since the filter cache is not thread-safe, do not run multiple
  // tests in parallel with those lattices
  val lattice1 = baseLatt.cachedFilter {
    bv1 =>
    (0 until 20) forall { ind => !bv1(2*ind) || !bv1(2*ind + 1) } }

  val lattice2 = baseLatt.filterObjectsWithBounds {
    obj => {
      val bv1 = baseLatt getLabel obj
      ((0 until 20) indexWhere { ind => bv1(2*ind) && bv1(2*ind + 1) }) match {
        case -1  => Left(obj)
        case ind => Right(BitSet(2*ind, 2*ind + 1).asInstanceOf[baseLatt.LatticeObject])
      }
    }
  }

  val lattice3 = baseLatt.filterWithBounds {
    (bv1, optFeasible, optInfeasible) => {
      ((0 until 20) indexWhere { ind => bv1(2*ind) && bv1(2*ind + 1) }) match {
        case -1  => optFeasible(_ => false)
        case ind => optInfeasible(bv2 => bv2(2*ind) && bv2(2*ind + 1))
      }
    }
  }

  property("maxMeet1") = {
    implicit val randomData = new SeededRandomDataSource(123)

    val result =
      Algorithms.maximalFeasibleObjectMeet(lattice1)(lattice1.bottom)
    val bv1 = lattice1 getLabel result

    bv1.isEmpty
  }

  property("maxMeet2") = {
    implicit val randomData = new SeededRandomDataSource(123)

    val result =
      Algorithms.maximalFeasibleObjectMeet(lattice2)(lattice2.bottom)
    val bv1 = lattice2 getLabel result

    bv1.isEmpty
  }

  property("maxMeet3") = {
    implicit val randomData = new SeededRandomDataSource(123)

    val result =
      Algorithms.maximalFeasibleObjectMeet(lattice3)(lattice3.bottom)
    val bv1 = lattice3 getLabel result

    bv1.isEmpty
  }

}
