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

package lattopt.util;

import scala.collection.immutable.BitSet;
import scala.collection.immutable.BitSet$;

/**
 * Efficient operations on Scala bit-sets. This class is written in Java
 * because the methods <code>nwords</code> and <code>word</code>, which give
 * access to the underlying machine words without copying, are
 * <code>protected</code> in Scala.
 */
public final class BitSetOps {

  private BitSetOps() {}

  /**
   * Check whether <code>x</code> is a subset of <code>y</code>. This is
   * much faster than <code>BitSet.subsetOf</code>, which constructs a range
   * and a closure for every call in Scala 2.11, and iterates over the
   * individual elements of <code>x</code> in Scala 2.13 and Scala 3.
   */
  public static boolean subsetOf(BitSet x, BitSet y) {
    final int n = x.nwords();
    for (int i = 0; i < n; ++i)
      if ((x.word(i) & ~y.word(i)) != 0L)
        return false;
    return true;
  }

  /**
   * Extract the elements <code>from, ..., from + width - 1</code> of
   * <code>x</code>, and subtract <code>from</code> from each of them.
   */
  public static BitSet slice(BitSet x, int from, int width) {
    final long[] res   = new long[(width + 63) >>> 6];
    final int    first = from >>> 6;
    final int    shift = from & 63;

    // words beyond the length of x are 0
    for (int i = 0; i < res.length; ++i) {
      res[i] = x.word(first + i) >>> shift;
      if (shift != 0)
        res[i] |= x.word(first + i + 1) << (64 - shift);
    }

    if ((width & 63) != 0)
      res[res.length - 1] &= (1L << (width & 63)) - 1;

    return BitSet$.MODULE$.fromBitMaskNoCopy(res);
  }

  /**
   * Copy a mutable bit-set. The method <code>toImmutable</code> of mutable
   * bit-sets is deprecated, because the result can share state with the
   * mutable set; <code>toBitMask</code> always creates a new array.
   */
  public static BitSet toImmutable(scala.collection.mutable.BitSet x) {
    return BitSet$.MODULE$.fromBitMaskNoCopy(x.toBitMask());
  }

}
