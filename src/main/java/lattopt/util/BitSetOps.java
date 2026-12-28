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

}
