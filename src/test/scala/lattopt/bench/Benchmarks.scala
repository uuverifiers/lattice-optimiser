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

package lattopt.bench;

import lattopt._
import lattopt.lattices._
import lattopt.algorithms._
import lattopt.util._

import scala.collection.immutable.BitSet
import scala.collection.mutable.{HashSet => MHashSet}
import scala.util.Random

/**
 * Use cases to evaluate the performance of the optimisation algorithms.
 *
 * Feasibility checks are assumed to be the dominating cost in practice
 * (e.g., calls to a Horn solver), so the main metric is the number of
 * evaluations of the feasibility predicate. This number is deterministic
 * for a given seed, unlike runtime. Every use case is run with several
 * seeds and usually several ways to define the filter; all of them have
 * to agree on the answer, otherwise the benchmark fails.
 *
 * Usage:
 *   sbt "Test/runMain lattopt.bench.Benchmarks [--only TEXT] [--seeds N]
 *          [--csv FILE] [--compare OLD.csv]"
 */
object Benchmarks {

  /** Counters updated by the feasibility predicates and by bFun */
  class Stats {
    var calls    = 0
    var bFuns    = 0
    val distinct = new MHashSet[Any]

    /** Count the evaluations of a predicate */
    def count[A](p : A => Boolean) : A => Boolean = { x =>
      calls = calls + 1
      distinct += x
      p(x)
    }
  }

  /** An instance, given by a function that constructs the lattice */
  abstract class UseCase(val name : String, val variant : String,
                         val ops : Seq[Op]) {
    type Label
    type Score
    def lattice(stats : Stats) : OptLattice[Label, Score]
  }

  def useCase[L, S](name : String, variant : String, ops : Op*)
                   (mk : Stats => OptLattice[L, S]) : UseCase =
    new UseCase(name, variant, ops) {
      type Label = L
      type Score = S
      def lattice(stats : Stats) = mk(stats)
    }

  /** The functions to be evaluated */
  sealed abstract class Op(val name : String) {
    /** Run the operation, and return the answer as a set of labels */
    def apply[L, S](l : OptLattice[L, S])
                   (implicit randomData : RandomDataSource) : Set[Any]
  }

  case object AllMaximal extends Op("maximal") {
    def apply[L, S](l : OptLattice[L, S])
                   (implicit randomData : RandomDataSource) : Set[Any] =
      (Algorithms.maximalFeasibleObjects(l)(l.bottom) map (l getLabel _)).toSet
  }

  case object Optimal extends Op("optimal") {
    def apply[L, S](l : OptLattice[L, S])
                   (implicit randomData : RandomDataSource) : Set[Any] =
      Algorithms.optimalFeasibleObjects(l)(l.bottom) map {
        x => (l getLabel x) : Any }
  }

  case object Meet extends Op("meet") {
    def apply[L, S](l : OptLattice[L, S])
                   (implicit randomData : RandomDataSource) : Set[Any] =
      Set(l getLabel Algorithms.maximalFeasibleObjectMeet(l)(l.bottom))
  }

  //////////////////////////////////////////////////////////////////////////////

  /** The filter methods, for predicates over sets of integers. */
  private def filterVariants[S](name : String, ops : Op*)
                               (base : => OptLattice[Set[Int], S])
                               (pred : Set[Int] => Boolean) : Seq[UseCase] =
    Seq(
      useCase(name, "filter", ops : _*) {
        st => base filter (st count pred) },
      useCase(name, "cached", ops : _*) {
        st => base cachedFilter (st count pred) },
      useCase(name, "bounds", ops : _*) { st =>
        val p = st count pred
        base.filterWithBounds { (x, optFeasible, optInfeasible) =>
          if (p(x)) optFeasible(p) else optInfeasible(y => !p(y))
        }
      })

  /** No element occurs together with its square (HCVS 2022 paper) */
  def squares(n : Int) =
    filterVariants("squares-" + n, AllMaximal, Optimal, Meet)(
      PowerSetLattice(0 to n) withScore (_.sum)) {
      s => !(s exists { x => s contains x*x }) }

  /** n independent conflicts, resulting in 2^n maximal objects; this is a
   *  stress test for IncomparablesSolver */
  def pairs(n : Int) =
    filterVariants("pairs-" + n, AllMaximal, Optimal, Meet)(
      PowerSetLattice(0 until 2*n) withScore (_.sum)) {
      s => (0 until n) forall { i => !(s(2*i) && s(2*i + 1)) } }

  /** Weighted independent sets in a random graph */
  def independentSet(nodes : Int, edges : Int, seed : Int) = {
    val rand = new Random(seed)
    val es   = for (_ <- 0 until edges) yield {
                 val a = rand nextInt nodes
                 (a, (a + 1 + rand.nextInt(nodes - 1)) % nodes)
               }
    val ws   = for (n <- 0 until nodes) yield (n, 1 + rand.nextInt(5))
    filterVariants("indepset-" + nodes + "-" + edges, AllMaximal, Optimal)(
      PowerSetLattice withScores ws) {
      s => !(es exists { case (a, b) => s(a) && s(b) }) }
  }

  /** A random k-CNF, clauses represented by their sets of models */
  private def randomCNF(vars : Int, clauses : Int, k : Int, seed : Int)
                      : IndexedSeq[BitSet] = {
    val rand = new Random(seed)
    for (_ <- 0 until clauses) yield {
      val lits = for (v <- rand.shuffle((0 until vars).toList) take k)
                 yield (v, rand.nextBoolean())
      BitSet((0 until (1 << vars)) filter { m =>
               lits exists { case (v, b) => ((m >> v) & 1) == (if (b) 1 else 0) }
             } : _*)
    }
  }

  private def sat(cnf : IndexedSeq[BitSet], vars : Int)(s : Set[Int]) =
    s.foldLeft(BitSet(0 until (1 << vars) : _*)) {
      case (models, c) => models & cnf(c) }.nonEmpty

  /** Maximal satisfiable subsets/MaxSAT, propositional analogue of MaxCHC */
  def maxSat(vars : Int, clauses : Int, seed : Int) = {
    val cnf = randomCNF(vars, clauses, 2, seed)
    filterVariants("maxsat-" + vars + "-" + clauses, AllMaximal, Optimal)(
      PowerSetLattice(0 until clauses))(sat(cnf, vars) _)
  }

  /** Minimal unsatisfiable subsets, using an inverted power-set */
  def mus(vars : Int, clauses : Int, seed : Int) = {
    val cnf = randomCNF(vars, clauses, 2, seed)
    val pred = sat(cnf, vars) _
    assert(!pred((0 until clauses).toSet))
    filterVariants("mus-" + vars + "-" + clauses, AllMaximal, Optimal)(
      PowerSetLattice inverted (0 until clauses))(s => !pred(s))
  }

  /**
   * Network repair, in the style of the SDN examples: choose the links to
   * be kept, as well as the packet types to be let through by a filter that
   * is placed on the last hop, such that no packet of a forbidden type can
   * get from node 0 to the last node. The set of packet types is chosen in
   * a dependent product, so that this use case is sensitive to the way in
   * which <code>bFun</code> is handled.
   */
  def network(nodes : Int, links : Int, types : Int, seed : Int) = {
    val rand   = new Random(seed)
    val target = nodes - 1
    // links only support some of the packet types
    val ls = for (_ <- 0 until links) yield {
               val a = rand nextInt target
               (a, a + 1 + rand.nextInt(target - a),
                ((0 until types) filter { _ => rand.nextInt(3) > 0 }).toSet)
             }
    val forbidden = (0 until (types + 1) / 2).toSet

    // links are sorted topologically by their source node
    def reaches(kept : Set[Int], t : Int) =
      (kept.toSeq map (ls(_)) sortBy (_._1)).foldLeft(Set(0)) {
        case (reached, (a, b, ts)) =>
          if (reached(a) && ts(t)) reached + b else reached
      } contains target

    def safe(p : (Set[Int], Set[Int])) =
      !(p._2 exists { t => forbidden(t) && reaches(p._1, t) })

    val name     = "network-" + links + "-" + types
    val ops      = List(AllMaximal, Optimal)
    def linkLatt = PowerSetLattice(0 until links)
    def typeLatt = PowerSetLattice(0 until types)

    def inner(variant : String)
             (f : (OptLattice[Set[Int], Int],
                   Set[Int] => Boolean) => OptLattice[Set[Int], Int]) =
      useCase(name, variant, ops : _*) { st =>
        val p = st count (safe _)
        linkLatt flatMap { l =>
          st.bFuns = st.bFuns + 1
          f(typeLatt, t => p((l, t))) map { t => (l, t) }
        }
      }

    // filter applied to the product as a whole
    def outer(variant : String)
             (f : (OptLattice[(Set[Int], Set[Int]), (Int, Int)],
                   ((Set[Int], Set[Int])) => Boolean) =>
                  OptLattice[(Set[Int], Set[Int]), (Int, Int)]) =
      useCase(name, variant, ops : _*) { st =>
        f(linkLatt flatMap { l =>
            st.bFuns = st.bFuns + 1
            typeLatt map { t => (l, t) }
          }, st count (safe _))
      }

    Seq(inner("inner-filter")(_ filter _),
        inner("inner-cached")(_ cachedFilter _),
        outer("outer-filter")(_ filter _),
        outer("outer-cached")(_ cachedFilter _))
  }

  /** A product, constructed by repeated application of <code>*</code> */
  private def starProduct(factors : Seq[OptLattice[BitSet, Int]])
                         : OptLattice[Seq[BitSet], Int] =
    (factors map { l => l map (Seq(_)) }) reduceLeft {
      (a, b) =>
        (a * b) map { case (x, y) => x ++ y } mapScore { case (x, y) => x + y }
    }

  /** Products of bit-sets, with random conflicts between any two elements of
   *  the factors */
  def product(factors : Int, width : Int, conflicts : Int, seed : Int) = {
    val rand = new Random(seed)
    val n    = factors * width
    val cs   = for (_ <- 0 until conflicts) yield {
                 val a = rand nextInt n
                 val b = (a + 1 + rand.nextInt(n - 1)) % n
                 (a / width, a % width, b / width, b % width)
               }
    def pred(x : Seq[BitSet]) =
      !(cs exists { case (i, a, j, b) => x(i)(a) && x(j)(b) })

    val name = "product-" + factors + "x" + width
    val ops  = List(AllMaximal, Optimal, Meet)

    for ((lattName, latt) <-
           List[(String, () => OptLattice[Seq[BitSet], Int])](
             ("star", () => starProduct(
                              Seq.fill(factors)(BitSetLattice(width)))),
             ("nary", () => ProductLattice(
                              Seq.fill(factors)(BitSetLattice(width)))
                              map { x => x }),
             ("flat", () => BitSetLattice.product(Seq.fill(factors)(width))
                              map { x => x }));
         cached <- List(false, true))
    yield useCase(name, lattName + (if (cached) "-cached" else "-filter"),
                  ops : _*) { st =>
      if (cached)
        latt() cachedFilter (st count pred)
      else
        latt() filter (st count pred)
    }
  }

  /** Products in which each of the factors has its own filter */
  def filteredFactors(factors : Int, width : Int, conflicts : Int, seed : Int) = {
    val rand  = new Random(seed)
    val preds = for (_ <- 0 until factors) yield {
      val cs = for (_ <- 0 until conflicts) yield {
                 val a = rand nextInt width
                 (a, (a + 1 + rand.nextInt(width - 1)) % width)
               }
      (x : BitSet) => !(cs exists { case (a, b) => x(a) && x(b) })
    }

    for (cached <- List(false, true))
    yield useCase("filtered-factors-" + factors + "x" + width,
                  if (cached) "star-cached" else "star-filter",
                  AllMaximal, Optimal, Meet) { st =>
      starProduct(
        for (p <- preds) yield {
          if (cached)
            BitSetLattice(width) cachedFilter (st count p)
          else
            BitSetLattice(width) filter (st count p)
        })
    }
  }

  private type Interval = (Option[BigInt], Option[BigInt])

  private def contains(x : Interval, p : Int) =
    (x._1 forall (_ <= p)) && (x._2 forall (_ >= p))

  /** Intervals of numbers in a big range, no interval can contain both
   *  numbers of a conflict */
  def intervals(size : Int, conflicts : Int, infinite : Boolean, seed : Int) = {
    val rand = new Random(seed)
    val cs   = for (_ <- 0 until conflicts)
               yield (rand nextInt size, rand nextInt size)
    def pred(x : Interval) =
      !(cs exists { case (a, b) => contains(x, a) && contains(x, b) })

    val name = (if (infinite) "intervals-" else "finite-intervals-") + size
    val ops  = List(AllMaximal, Optimal, Meet)
    Seq(
      useCase(name, "filter", ops : _*) { st =>
        IntervalLattice(0, size - 1, infinite) filter (st count pred) },
      useCase(name, "cached", ops : _*) { st =>
        IntervalLattice(0, size - 1, infinite) cachedFilter (st count pred) })
  }

  /** Maximal rectangles in a grid that do not contain any of the given points */
  def rectangles(size : Int, points : Int, seed : Int) = {
    val rand = new Random(seed)
    val ps   = for (_ <- 0 until points)
               yield (rand nextInt size, rand nextInt size)
    def pred(x : (Interval, Interval)) =
      !(ps exists { case (a, b) => contains(x._1, a) && contains(x._2, b) })

    def latt = IntervalLattice(0, size - 1) * IntervalLattice(0, size - 1)
    val name = "rectangles-" + size
    val ops  = List(AllMaximal, Optimal)
    Seq(
      useCase(name, "filter", ops : _*) { st => latt filter (st count pred) },
      useCase(name, "cached", ops : _*) { st =>
        latt cachedFilter (st count pred) })
  }

  def useCases : Seq[UseCase] =
    squares(16) ++
    squares(50) ++
    pairs(6) ++
    independentSet(16, 24, 1) ++
    maxSat(6, 20, 1) ++
    mus(5, 18, 1) ++
    network(6, 12, 4, 1) ++
    network(6, 14, 10, 2) ++
    product(2, 32, 5, 1) ++
    product(12, 2, 6, 1) ++
    product(12, 5, 5, 1) ++
    filteredFactors(3, 8, 2, 1) ++
    intervals(1000, 10, true, 1) ++
    intervals(1000, 10, false, 1) ++
    rectangles(10, 6, 1)

  //////////////////////////////////////////////////////////////////////////////

  case class Result(key : String, answers : Int,
                    calls : Double, distinct : Double, bFuns : Double,
                    millis : Double)

  private val header = "benchmark,answers,calls,distinct,bfuns,millis"

  private def runOnce(uc : UseCase, op : Op, seed : Int) = {
    val stats = new Stats
    implicit val randomData = new SeededRandomDataSource(seed)
    val start  = System.nanoTime
    val answer = op(uc lattice stats)
    (answer, stats, (System.nanoTime - start) / 1e6)
  }

  private def median(xs : Seq[Double]) : Double = {
    val s = xs.sorted
    (s((s.size - 1) / 2) + s(s.size / 2)) / 2
  }

  private def run(uc : UseCase, op : Op, seeds : Int) : (Result, Set[Any]) = {
    runOnce(uc, op, 0) // warm-up
    val runs    = for (s <- 0 until seeds) yield runOnce(uc, op, s)
    val answers = (runs map (_._1)).toSet
    val key     = uc.name + "/" + op.name + "/" + uc.variant
    if (answers.size != 1)
      sys error (key + ": answer depends on the random seed")
    def mean(f : Stats => Int) =
      (runs map { r => f(r._2).toDouble }).sum / seeds
    (Result(key, answers.head.size, mean(_.calls), mean(_.distinct.size),
            mean(_.bFuns), median(runs map (_._3))),
     answers.head)
  }

  private def readCSV(file : String) : Map[String, Result] = {
    val source = scala.io.Source.fromFile(file)
    try {
      (for (line <- source.getLines() drop 1) yield {
         val f = line split ","
         f(0) -> Result(f(0), f(1).toInt, f(2).toDouble, f(3).toDouble,
                        f(4).toDouble, f(5).toDouble)
       }).toMap
    } finally {
      source.close
    }
  }

  private def fmt(format : String, args : Any*) : String =
    format.formatLocal(java.util.Locale.ROOT, args : _*)

  def main(args : Array[String]) : Unit = {
    val options = Set("--only", "--seeds", "--csv", "--compare")
    if (args.size % 2 != 0 ||
        !(args grouped 2 forall { a => options contains a(0) })) {
      Console.err.println("Options: " + (options mkString " X, ") + " X")
      sys exit 1
    }

    val opts    = (args grouped 2 map { a => a(0) -> a(1) }).toMap
    val seeds   = opts.getOrElse("--seeds", "5").toInt
    val old     = (opts get "--compare") map (readCSV _)
    assert(seeds > 0)

    println(fmt("%-36s %7s %10s %10s %9s %9s%s",
                "benchmark", "answers", "calls", "distinct", "bFun", "ms",
                if (old.isDefined) "   calls    time  (new/old)" else ""))

    val expected = new scala.collection.mutable.HashMap[String, Set[Any]]
    val results =
      for (uc <- useCases; op <- uc.ops;
           if (uc.name + "/" + op.name + "/" + uc.variant) contains
                opts.getOrElse("--only", ""))
      yield {
        val (r, answer) = run(uc, op, seeds)

        // all variants of a use case have to produce the same answer
        if (expected.getOrElseUpdate(uc.name + "/" + op.name, answer) != answer)
          sys error (r.key + ": answer differs from the other variants")

        val comparison =
          (for (o <- old; q <- o get r.key) yield {
             if (q.answers != r.answers)
               sys error (r.key + ": number of answers changed from " +
                          q.answers + " to " + r.answers)
             fmt(" %7.2f %7.2f", r.calls / (q.calls max 1.0),
                 r.millis / (q.millis max 0.001))
           }) getOrElse ""

        println(fmt("%-36s %7d %10.1f %10.1f %9.1f %9.2f%s",
                    r.key, r.answers, r.calls, r.distinct, r.bFuns, r.millis,
                    comparison))
        r
      }

    for (file <- opts get "--csv") {
      val out = new java.io.PrintWriter(file)
      try {
        out println header
        for (r <- results)
          out println fmt("%s,%d,%.1f,%.1f,%.1f,%.3f",
                          r.key, r.answers, r.calls, r.distinct, r.bFuns, r.millis)
      } finally {
        out.close
      }
    }
  }

}
