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

import org.scalacheck.Properties

object BitSetLatticeTests extends Properties("BitSetLattice") {

  property("Simple BitSetLattice(8)") = {
    val lattice1 = BitSetLattice(8)
    val lattice2 = for (x <- lattice1) yield (for (n <- x) yield (1 << n)).sum

    var x = lattice2.bottom

    assert(lattice2.getLabel(x) == 0)

    while (lattice2.succ(x).hasNext) {
      x = lattice2.succ(x).next()
      assert((0 until 256) contains lattice2.getLabel(x))
    }

    assert(x == lattice2.top && lattice2.getLabel(x) == 255)

    while (lattice2.pred(x).hasNext)
      x = lattice2.pred(x).next()

    x == lattice2.bottom
  }

  property("Inverted BitSetLattice(8)") = {
    val lattice = BitSetLattice.inverted(8)

    var x = lattice.bottom
    while (lattice.succ(x).hasNext)
      x = lattice.succ(x).next()

    lattice.getLabel(x) == lattice.bottom
  }

}
