/**
 * Copyright (c) 2026 Philipp Ruemmer. All rights reserved.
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

import lattopt.util.BitSetOps

import org.scalacheck.{Prop, Properties}

import scala.collection.immutable.BitSet
import scala.collection.mutable.{BitSet => MBitSet}
import scala.util.Random

object BitSetOpsTests extends Properties("BitSetOps") {

  /** Compare with the library method, for sets of different lengths */
  property("subsetOf") = Prop.delay {
    val rand = new Random(0)
    def randSet(width : Int) =
      BitSet((for (_ <- 0 until rand.nextInt(6)) yield rand.nextInt(width)) : _*)
    val widths = List(4, 64, 65, 128, 129, 300)

    (0 until 1000) forall { _ =>
      widths forall { w1 =>
        widths forall { w2 =>
          val x = randSet(w1)
          val y = randSet(w2)
          BitSetOps.subsetOf(x, y) == (x subsetOf y) &&
          BitSetOps.subsetOf(x, x | y) && BitSetOps.subsetOf(x & y, y)
        }
      }
    }
  }

  /** Slices that start, end, or are contained in different machine words */
  property("slice") = Prop.delay {
    val rand   = new Random(0)
    val bounds = List(0, 1, 5, 63, 64, 65, 127, 128, 129, 192, 300)

    (0 until 100) forall { _ =>
      val x = BitSet((0 until 300) filter { _ => rand.nextBoolean() } : _*)
      List(x, x filter (_ < 70), BitSet()) forall { y =>
        bounds forall { from =>
          bounds forall { width =>
            val expected =
              BitSet((0 until width) filter { n => y(from + n) } : _*)
            val slice = BitSetOps.slice(y, from, width)
            slice == expected && slice.hashCode == expected.hashCode
          }
        }
      }
    }
  }

  /** The result must not change when the mutable set is modified */
  property("toImmutable") = Prop.delay {
    List(0, 1, 64, 65, 128, 129, 300) forall { width =>
      val x = new MBitSet
      x ++= (0 until width)

      val expected = BitSet((0 until width) : _*)
      val copy     = BitSetOps.toImmutable(x)
      val equal    = copy == expected && copy.hashCode == expected.hashCode

      for (n <- 0 until width)
        x -= n
      equal && copy == expected
    }
  }

}
