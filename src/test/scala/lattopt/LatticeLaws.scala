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

import lattopt.lattices._
import lattopt.algorithms.{Algorithms, AnytimeResult}
import lattopt.util.SeededRandomDataSource

import org.scalacheck.{Prop, Properties}

import scala.util.Random

/**
 * Exhaustive checks of the contracts documented in <code>Lattice</code>
 * and <code>OptLattice</code>, and of the search algorithms, on small
 * finite lattices. Most checks are cubic in the number of objects, so the
 * lattices should have at most ~100 objects.
 *
 * Lattices are passed as functions, and constructed afresh for every
 * property: caching lattices are not thread-safe, and sbt can run
 * properties in parallel.
 */
object LatticeLaws {

  /** Succeed iff there are no violations, otherwise report the first one */
  private def noViolation(violations : Iterator[String]) : Prop =
    if (violations.hasNext)
      Prop.falsified :| violations.next()
    else
      Prop.proved

  /**
   * Laws of plain lattices. Objects have to be provided explicitly to
   * support lattices that do not implement <code>objectIterator</code> yet.
   */
  def orderLaws[L <: Lattice[_]]
               (name : String, mk : () => L)
               (objects : L => Seq[Any]) : Properties =
    new Properties(name) {

      private def law(lawName : String)
                     (f : (L, IndexedSeq[Any]) => Iterator[String]) =
        property(lawName) = Prop.delay {
          val l = mk()
          noViolation(f(l, objects(l).toIndexedSeq))
        }

      law("nodeCount") { (l, objs) =>
        Iterator(
          (objs.distinct.size == objs.size, "duplicate objects"),
          (l.nodeCount == BigInt(objs.size),
           "nodeCount is " + l.nodeCount + ", but there are " + objs.size +
           " objects")) collect { case (false, msg) => msg }
      }

      law("partial order") { (l, objs) =>
        val os = objs.asInstanceOf[IndexedSeq[l.LatticeObject]]
        import l.latticeOrder.{lteq, tryCompare}
        (for (x <- os.iterator; if !lteq(x, x))
         yield "not reflexive: " + x) ++
        (for (x <- os.iterator; y <- os.iterator;
              if lteq(x, y) && lteq(y, x) && x != y)
         yield "not antisymmetric: " + x + ", " + y) ++
        (for (x <- os.iterator; y <- os.iterator; if lteq(x, y);
              z <- os.iterator; if lteq(y, z) && !lteq(x, z))
         yield "not transitive: " + x + ", " + y + ", " + z) ++
        (for (x <- os.iterator; y <- os.iterator;
              expected = (lteq(x, y), lteq(y, x)) match {
                case (true, true)   => Some(0)
                case (true, false)  => Some(-1)
                case (false, true)  => Some(1)
                case (false, false) => None
              };
              if (tryCompare(x, y) map (Integer.signum(_))) != expected)
         yield "tryCompare inconsistent with lteq: " + x + ", " + y)
      }

      law("top and bottom") { (l, objs) =>
        val os = objs.asInstanceOf[IndexedSeq[l.LatticeObject]]
        for (x <- os.iterator;
             if !l.latticeOrder.lteq(l.bottom, x) ||
                !l.latticeOrder.lteq(x, l.top))
        yield "not between bottom and top: " + x
      }

      law("join and meet") { (l, objs) =>
        val os = objs.asInstanceOf[IndexedSeq[l.LatticeObject]]
        import l.latticeOrder.lteq
        for (x <- os.iterator; y <- os.iterator;
             j = l.join(x, y); m = l.meet(x, y);
             if !(lteq(x, j) && lteq(y, j) &&
                  lteq(m, x) && lteq(m, y) &&
                  (os forall { z =>
                     (!(lteq(x, z) && lteq(y, z)) || lteq(j, z)) &&
                     (!(lteq(z, x) && lteq(z, y)) || lteq(z, m)) })))
        yield "join/meet not least/greatest bound: " + x + ", " + y +
              ", join " + j + ", meet " + m
      }

      law("succ and pred") { (l, objs) =>
        val os = objs.asInstanceOf[IndexedSeq[l.LatticeObject]]
        import l.latticeOrder.lt
        def covers(x : l.LatticeObject, y : l.LatticeObject) =
          lt(x, y) && !(os exists { z => lt(x, z) && lt(z, y) })
        for (x <- os.iterator;
             (dir, actual, expected) <-
               Iterator(
                 ("succ", (l succ x).toSet, (os filter (covers(x, _))).toSet),
                 ("pred", (l pred x).toSet, (os filter (covers(_, x))).toSet));
             if actual != expected)
        yield dir + "(" + x + ") is " + actual + ", expected " + expected
      }
    }

  /** Laws of the <code>intermediate</code> method */
  def intermediateLaws[L <: Lattice[_]](name : String, mk : () => L)
                                       (objects : L => Seq[Any]) : Properties =
    new Properties(name) {
      property("intermediate") = Prop.delay {
        val l  = mk()
        val os = objects(l).toIndexedSeq.asInstanceOf[IndexedSeq[l.LatticeObject]]
        import l.latticeOrder.lteq
        implicit val randomData = new SeededRandomDataSource(0)
        noViolation(
          for (x <- os.iterator; y <- os.iterator; if lteq(x, y);
               pos <- Iterator(0.0, 0.3, 0.5, 1.0);
               z = l.intermediate(x, y, pos);
               if !lteq(x, z) || !lteq(z, y) ||
                  (pos == 0.0 && z != x) || (pos == 1.0 && z != y))
          yield "intermediate(" + x + ", " + y + ", " + pos + ") is " + z)
      }
    }

  /**
   * Laws of optimisation lattices, including the search algorithms. The
   * flag <code>empty</code> tells whether the lattice is supposed to have no
   * feasible objects.
   */
  def optLaws[Label, Score](name : String,
                            mk : () => OptLattice[Label, Score],
                            empty : Boolean = false) : Properties =
    new Properties(name) {
      type L = OptLattice[Label, Score]

      include(orderLaws[L]("lattice", mk)(_.objectIterator.toSeq))
      include(intermediateLaws[L]("lattice", mk)(_.objectIterator.toSeq))

      property("feasibility") = Prop.delay {
        val l  = mk()
        val os = l.objectIterator.toIndexedSeq
        noViolation(
          (for (x <- Iterator(l.bottom); if l.isFeasible(x) == empty)
           yield "bottom is " + (if (empty) "feasible" else "infeasible")) ++
          (for (x <- os.iterator; y <- os.iterator;
                if l.latticeOrder.lteq(x, y) &&
                   l.isFeasible(y) && !l.isFeasible(x))
           yield "not downward-closed: " + x + ", " + y) ++ {
            val actual   = l.feasibleObjectIterator.toList
            val expected = os filter (l isFeasible _)
            if (actual.size == expected.size && actual.toSet == expected.toSet)
              Iterator.empty
            else
              Iterator("feasibleObjectIterator yields " + actual.size +
                       " objects, expected " + expected.size)
          })
      }

      property("monotone score") = Prop.delay {
        val l  = mk()
        val os = l.objectIterator.toIndexedSeq
        noViolation(
          for (x <- os.iterator; y <- os.iterator;
               if l.latticeOrder.lteq(x, y) &&
                  l.scoreOrder.gt(l toScore x, l toScore y))
          yield "score decreases from " + x + " to " + y)
      }

      property("feasibleMax") = Prop.delay {
        val l = mk()
        noViolation(
          for (x <- l.objectIterator;
               r = l feasibleMax x;
               if (r match {
                     case None    => l isFeasible x
                     case Some(y) => !(l isFeasible x) || !(l isFeasible y) ||
                                     !l.latticeOrder.lteq(x, y)
                   }))
          yield "feasibleMax(" + x + ") is " + r)
      }

      property("oneStepDifference") = Prop.delay {
        val l  = mk()
        val os = l.objectIterator.toIndexedSeq
        import l.latticeOrder.{lteq, lt}
        noViolation(
          for (x <- os.iterator; y <- os.iterator; if lt(x, y);
               r <- l.oneStepDifference(x, y).iterator;
               if l.meet(y, r) != x ||
                  (os exists { z => lteq(x, z) && !lteq(y, z) && !lteq(z, r) }))
          yield "oneStepDifference(" + x + ", " + y + ") is " + r)
      }

      property("notBelow") = Prop.delay {
        val l        = mk()
        val os       = l.objectIterator.toIndexedSeq
        val feasible = os filter (l isFeasible _)
        val rand     = new Random(0)
        import l.latticeOrder.lteq

        // all sequences of one or two constraints, and some longer ones
        def constraints(lb : l.LatticeObject) = {
          val above = os filter (lteq(lb, _))
          (for (x <- above.iterator) yield Seq(x)) ++
          (for (x <- above.iterator; y <- above.iterator) yield Seq(x, y)) ++
          (for (n <- Iterator.range(0, 20))
           yield Seq.fill(3 + n / 4)(above(rand nextInt above.size)))
        }

        noViolation(
          for (lb <- feasible.iterator; comps <- constraints(lb);
               res      = l.notBelow(lb, comps).toList;
               expected = feasible filter { x =>
                            lteq(lb, x) && !(comps exists (lteq(x, _))) };
               if !(res forall { x =>
                      (l isFeasible x) && lteq(lb, x) &&
                      (comps exists { c => !lteq(x, c) }) }) ||
                  !(expected forall { x => res exists (lteq(_, x)) }))
          yield "notBelow(" + lb + ", " + comps + ") is " + res)
      }

      property("incomparableFeasibleObjects") = Prop.delay {
        val l        = mk()
        val os       = l.objectIterator.toIndexedSeq
        val feasible = os filter (l isFeasible _)
        import l.latticeOrder.{lteq, tryCompare}
        noViolation(
          for (lb <- feasible.iterator; comp <- os.iterator;
               incomps  = l.incomparableFeasibleObjects(lb, comp).toList;
               expected = feasible filter { x =>
                            lteq(lb, x) && tryCompare(x, comp).isEmpty };
               if !(incomps forall (expected contains _)) ||
                  !(expected forall { x => incomps exists (lteq(_, x)) }))
          yield "incomparableFeasibleObjects(" + lb + ", " + comp + ") is " +
                incomps)
      }

      property("search") = Prop.delay {
        val l        = mk()
        val feasible = (l.objectIterator filter (l isFeasible _)).toIndexedSeq
        import l.latticeOrder.{lteq, lt}
        noViolation(
          for (seed <- Iterator.range(0, 3); lb <- feasible.iterator;
               maximal = feasible filter { x =>
                 lteq(lb, x) && !(feasible exists (lt(x, _))) };
               best    = (maximal map (l toScore _)) max l.scoreOrder;
               optimal = maximal filter { x =>
                 l.scoreOrder.equiv(l toScore x, best) };
               msg <- {
                 implicit val randomData = new SeededRandomDataSource(seed)
                 val maxRes  = Algorithms.maximalFeasibleObjects(l)(lb).toList
                 val optRes  = Algorithms.optimalFeasibleObjects(l)(lb)
                 val anyRes  = Algorithms.anytimeOptimalFeasibleObjects(l)(
                                                               lb, () => false)
                 val meetRes = Algorithms.maximalFeasibleObjectMeet(l)(lb)
                 Iterator(
                   (maxRes.size == maximal.size && maxRes.toSet == maximal.toSet,
                    "maximalFeasibleObjects: " + maxRes + ", expected " + maximal),
                   (optRes == optimal.toSet,
                    "optimalFeasibleObjects: " + optRes + ", expected " + optimal),
                   (anyRes == AnytimeResult(optimal.toSet, true),
                    "anytimeOptimalFeasibleObjects: " + anyRes +
                    ", expected " + optimal),
                   (meetRes == l.nmeet(maximal : _*),
                    "maximalFeasibleObjectMeet: " + meetRes)
                 ) collect {
                   case (false, m) => "seed " + seed + ", above " + lb + ": " + m
                 }
               })
          yield msg)
      }
    }

}
