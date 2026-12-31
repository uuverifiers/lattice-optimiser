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

import scala.collection.immutable.BitSet

object Main extends App {

  {
    println("Lattice test 1")

    val lattice1 = BitSetLattice(8)
    val lattice2 = for (x <- lattice1) yield (for (n <- x) yield (1 << n)).sum

    println(lattice1)
    println(lattice2)

    println(lattice1.incomparableFeasibleObjects(
      BitSet(1).asInstanceOf[lattice1.LatticeObject],
      // lattice1.bottom,
      BitSet(1, 2).asInstanceOf[lattice1.LatticeObject]).toList)
  }

  println()

  {
    println("Lattice test 2")

    val lattice1 =
      for (bv1 <- BitSetLattice(4);
           bv2 <- BitSetLattice(6);
           if !bv1(0) || !bv2(0))
      yield (bv1, bv2, bv1.size + bv2.size)

    println(lattice1)
    println("bottom: " + lattice1.getLabel(lattice1.bottom) + ", " +
      lattice1.isFeasible(lattice1.bottom))
    println("top:    " + lattice1.getLabel(lattice1.top) + ", " +
      lattice1.isFeasible(lattice1.top))
  }

  {
    println("Lattice test 3")

    val lattice3 = IntervalLattice(2,4)
    println(lattice3)
    println("top: " + lattice3.getLabel(lattice3.top))
    println("bottom: " + lattice3.getLabel(lattice3.bottom))
    println((lattice3.succ(lattice3.bottom) map (lattice3.getLabel(_))).toList)
    println((for (o <- lattice3.succ(lattice3.bottom);
                  o2 <- lattice3.succ(o))
    yield lattice3.getLabel(o2)).toList)

  }


}
