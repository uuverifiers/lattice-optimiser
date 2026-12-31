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

import java.io.{BufferedReader, InputStreamReader, IOException, PrintWriter}
import java.util.{Timer, TimerTask}

import scala.util.Random

/**
 * Comparison of the library with optimising SMT solvers (OptiMathSAT and Z3),
 * on random instances that can be expressed directly in SMT-LIB. The results
 * are discussed in doc/smt-comparison.md.
 *
 * Usage:
 *   sbt "Test/runMain lattopt.bench.SMTComparison
 *          [--optimathsat PATH] [--z3 PATH] [--only TEXT] [--seeds N]
 *          [--timeout SECONDS] [--csv FILE] [--smt-dir DIR]"
 *
 * Solvers are only run if the path of their binary is given. The option
 * --smt-dir writes the instances to files, in the format of OptiMathSAT.
 */
object SMTComparison {

  import Benchmarks.{Op, AllMaximal, Optimal}

  /** Number of random instances for each problem */
  private val InstanceNum = 3

  private class TimeoutException extends RuntimeException

  /** Counts the predicate calls, and stops the search after the time limit.
   *  The time is only checked when the predicate is called. */
  private class Calls(limitMillis : Double) {
    private val start = System.nanoTime
    var num = 0
    def millis = (System.nanoTime - start) / 1e6
    def inc() : Unit = {
      num = num + 1
      if (millis > limitMillis)
        throw new TimeoutException
    }
  }

  /** One way to solve an instance using the library */
  private abstract class Variant(val name : String) {
    def run(op : Op, calls : Calls)
           (implicit randomData : RandomDataSource) : Set[Any]
  }

  private def variant[L, S](name : String)
                           (lattice : Calls => OptLattice[L, S]) =
    new Variant(name) {
      def run(op : Op, calls : Calls)
             (implicit randomData : RandomDataSource) = op(lattice(calls))
    }

  /**
   * An instance. The strings contain SMT-LIB commands.
   *
   * @param score       the optimisation goals for a label of the lattice
   * @param constraints declarations and assertions
   * @param goals       lexicographic optimisation goals
   * @param limits      optimisation goals whose Pareto optima are the maximal
   *                    objects, if there are any
   * @param softWeights weights of the soft constraints; the solvers minimise
   *                    the sum of the weights that are violated
   * @param bitVectors  alternative constraints and goals that use bit-vectors
   */
  private case class Instance(name        : String,
                              variants    : Seq[Variant],
                              score       : Any => Seq[BigInt],
                              constraints : String,
                              goals       : String,
                              limits      : Option[String],
                              softWeights : Seq[Int] = List(),
                              bitVectors  : Option[(String, String)] = None) {
    val ops = List(Optimal) ++ (for (_ <- limits) yield AllMaximal)
  }

  //////////////////////////////////////////////////////////////////////////////

  private type Interval = (BigInt, BigInt)

  private def contains(x : Interval, p : Int) = x._1 <= p && p <= x._2

  /** The limits of a finite interval, given by its label */
  private def limits(label : Any) : Interval =
    (label : @unchecked) match {
      case (Some(a : BigInt), Some(b : BigInt)) => (a, b)
    }

  private def length(label : Any) : BigInt = {
    val (a, b) = limits(label)
    b - a + 1
  }

  private def finiteIntervals(size : Int) =
    IntervalLattice(0, size - 1, infinite = false)

  private def intervalDecl(l : String, u : String, size : Int) =
    "(declare-const " + l + " Int)\n(declare-const " + u + " Int)\n" +
    "(assert (and (<= 0 " + l + ") (<= " + l + " " + u + ") " +
    "(<= " + u + " " + (size - 1) + ")))\n"

  /** Intervals in the range <code>0, ..., size - 1</code> that do not contain
   *  both numbers of any of the conflicts */
  private def intervals(size : Int, conflictNum : Int)(seed : Int) = {
    val rand      = new Random(seed)
    val conflicts =
      for (_ <- 0 until conflictNum) yield {
        val (a, b) = (rand nextInt size, rand nextInt size)
        (a min b, a max b)
      }

    def violated(x : Interval) =
      conflicts find { case (a, b) => x._1 <= a && b <= x._2 }

    val cached = variant("cached") { calls =>
      finiteIntervals(size) cachedFilter { x =>
        calls.inc()
        violated(limits(x)).isEmpty
      }
    }

    // extend feasible intervals first upwards, then downwards; if an interval
    // is infeasible, the violated conflict is the explanation
    val greedy = variant("greedy") { calls =>
      val base = finiteIntervals(size)
      base filterObjectsWithBounds { x =>
        calls.inc()
        if (base isEmpty x)
          Left(x)
        else
          violated(x) match {
            case Some((a, b)) =>
              Right((BigInt(a), BigInt(b)))
            case None => {
              var upper = size - 1
              for ((a, b) <- conflicts)
                if (x._1 <= a && b <= upper)
                  upper = b - 1
              var lower = 0
              for ((a, b) <- conflicts)
                if (lower <= a && b <= upper)
                  lower = a + 1
              Left((BigInt(lower), BigInt(upper)))
            }
          }
      }
    }

    Instance("intervals-" + size + "-" + conflictNum + "-" + seed,
             List(cached, greedy),
             x => List(length(x)),
             intervalDecl("l", "u", size) +
             (for ((a, b) <- conflicts)
              yield "(assert (or (> l " + a + ") (< u " + b + ")))\n").mkString,
             "(maximize (+ (- u l) 1))\n",
             Some("(maximize u)\n(minimize l)\n"))
  }

  /** Rectangles in a square that do not contain any of the given points. Either
   *  the width is optimised first, then the height, or the area is optimised */
  private def rectangles(size : Int, pointNum : Int, area : Boolean = false)
                        (seed : Int) = {
    val rand   = new Random(seed)
    val points = for (_ <- 0 until pointNum)
                 yield (rand nextInt size, rand nextInt size)

    def violated(x : Interval, y : Interval) =
      points find { case (a, b) => contains(x, a) && contains(y, b) }

    def square =
      finiteIntervals(size) * finiteIntervals(size)

    // the area is also represented as a pair, to have the same type of scores
    def lattice =
      if (area)
        square mapScore { case (w, h) => (w * h, BigInt(0)) }
      else
        square mapScore { case (w, h) => (w, h) }

    val cached = variant("cached") { calls =>
      lattice cachedFilter {
        case (x, y) => {
          calls.inc()
          violated(limits(x), limits(y)).isEmpty
        }
      }
    }

    /** Extend an interval in both directions, up to the next obstacles */
    def extend(x : Interval, obstacles : Seq[Int]) : Interval =
      (((obstacles filter (_ < x._1)) :+ -1).max + 1,
       ((obstacles filter (_ > x._2)) :+ size).min - 1)

    val greedy = variant("greedy") { calls =>
      val base = lattice
      base filterObjectsWithBounds { obj =>
        calls.inc()
        val (x, y) = obj.asInstanceOf[(Interval, Interval)]
        def result(x : Interval, y : Interval) =
          (x, y).asInstanceOf[base.LatticeObject]

        if (x._1 > x._2 || y._1 > y._2)
          Left(obj)
        else
          violated(x, y) match {
            case Some((a, b)) =>
              Right(result((BigInt(a), BigInt(a)), (BigInt(b), BigInt(b))))
            case None => {
              val x2 = extend(x, for ((a, b) <- points; if contains(y, b))
                                 yield a)
              val y2 = extend(y, for ((a, b) <- points; if contains(x2, a))
                                 yield b)
              Left(result(x2, y2))
            }
          }
      }
    }

    val name =
      "rectangles-" + (if (area) "area-" else "") +
      size + "-" + pointNum + "-" + seed

    def score(label : Any) =
      (label : @unchecked) match {
        case (x, y) if area => List(length(x) * length(y))
        case (x, y)         => List(length(x), length(y))
      }

    val constraints =
      intervalDecl("l1", "u1", size) + intervalDecl("l2", "u2", size) +
      (for ((a, b) <- points)
       yield "(assert (or (> l1 " + a + ") (< u1 " + a + ") " +
                         "(> l2 " + b + ") (< u2 " + b + ")))\n").mkString

    if (area)
      Instance(name, List(cached, greedy), score _, constraints,
               "(declare-const area Int)\n" +
               "(assert (= area (* (+ (- u1 l1) 1) (+ (- u2 l2) 1))))\n" +
               "(maximize area)\n",
               None,
               bitVectors = Some(areaBitVectors(size, points)))
    else
      Instance(name, List(cached, greedy), score _, constraints,
               "(maximize (+ (- u1 l1) 1))\n(maximize (+ (- u2 l2) 1))\n",
               Some("(maximize u1)\n(minimize l1)\n" +
                    "(maximize u2)\n(minimize l2)\n"))
  }

  /** Rectangles with maximum area, encoded using bit-vectors that are wide
   *  enough to represent the area of the whole square */
  private def areaBitVectors(size : Int, points : Seq[(Int, Int)])
                           : (String, String) = {
    val width = (BigInt(size) * size).bitLength
    def const(n : Int) = "(_ bv" + n + " " + width + ")"
    def decl(x : String) =
      "(declare-const " + x + " (_ BitVec " + width + "))\n"
    def interval(l : String, u : String) =
      decl(l) + decl(u) +
      "(assert (and (bvule " + l + " " + u + ") " +
      "(bvult " + u + " " + const(size) + ")))\n"
    def length(l : String, u : String) =
      "(bvadd (bvsub " + u + " " + l + ") " + const(1) + ")"

    (interval("l1", "u1") + interval("l2", "u2") +
     (for ((a, b) <- points)
      yield "(assert (or (bvugt l1 " + const(a) + ") " +
                        "(bvult u1 " + const(a) + ") " +
                        "(bvugt l2 " + const(b) + ") " +
                        "(bvult u2 " + const(b) + ")))\n").mkString +
     decl("area") +
     "(assert (= area (bvmul " + length("l1", "u1") + " " +
                                length("l2", "u2") + ")))\n",
     "(maximize area)\n")
  }

  /** Weighted independent sets in a random graph */
  private def independentSets(nodes : Int, edgeNum : Int)(seed : Int) = {
    val rand    = new Random(seed)
    val edges   = for (_ <- 0 until edgeNum) yield {
                    val a = rand nextInt nodes
                    (a, (a + 1 + rand.nextInt(nodes - 1)) % nodes)
                  }
    val weights = for (_ <- 0 until nodes) yield (1 + rand.nextInt(5))

    val cached = variant("cached") { calls =>
      PowerSetLattice.withScores((0 until nodes) zip weights) cachedFilter { s =>
        calls.inc()
        !(edges exists { case (a, b) => s(a) && s(b) })
      }
    }

    Instance("indepset-" + nodes + "-" + edgeNum + "-" + seed,
             List(cached),
             label => (label : @unchecked) match {
               case s : Set[_] =>
                 List((s.toSeq map { x =>
                         BigInt(weights(x.asInstanceOf[Int])) }).sum) },
             (for (n <- 0 until nodes)
              yield "(declare-const x" + n + " Bool)\n").mkString +
             (for ((a, b) <- edges)
              yield "(assert (or (not x" + a + ") (not x" + b + ")))\n").mkString +
             (for ((w, n) <- weights.zipWithIndex)
              yield "(assert-soft x" + n + " :weight " + w +
                    " :id goal)\n").mkString,
             "", None, weights)
  }

  /** The problems, each with a function to generate instances */
  private val problems : Seq[Int => Instance] =
    List(intervals(1000, 10) _,
         intervals(1000, 1000) _,
         intervals(1000000, 10) _,
         intervals(1000000, 1000) _,
         intervals(1000000000, 10) _,
         intervals(1000000000, 1000) _,
         rectangles(100, 20) _,
         rectangles(1000, 20) _,
         rectangles(1000, 100) _,
         rectangles(1000000, 20) _,
         rectangles(100, 20, true) _,
         rectangles(1000, 20, true) _,
         rectangles(1000, 100, true) _,
         rectangles(1000000, 20, true) _,
         independentSets(16, 24) _,
         independentSets(30, 60) _,
         independentSets(50, 100) _,
         independentSets(100, 200) _)

  //////////////////////////////////////////////////////////////////////////////

  /**
   * The outcome for one instance.
   *
   * @param millis   median runtime, if there are any complete runs
   * @param complete whether all runs were complete
   * @param calls    mean number of predicate calls
   * @param answer   the value of the optimum, or the number of maximal objects
   */
  private case class Outcome(millis : Option[Double], complete : Boolean,
                             calls : Option[Double], answer : Option[String])

  private val Timeout = Outcome(None, false, None, None)

  private def median(xs : Seq[Double]) : Double = {
    val s = xs.sorted
    (s((s.size - 1) / 2) + s(s.size / 2)) / 2
  }

  /** Run the library with several seeds, giving up after two timeouts */
  private def runLibrary(instance : Instance, variant : Variant, op : Op,
                         seeds : Int, limitMillis : Double) : Outcome = {
    def runOnce(seed : Int) : Option[(Double, Int, Set[Any])] = {
      implicit val randomData = new SeededRandomDataSource(seed)
      val calls = new Calls(limitMillis)
      try {
        val answer = variant.run(op, calls)
        Some((calls.millis, calls.num, answer))
      } catch {
        case _ : TimeoutException => None
      }
    }

    // warm-up, using different seeds
    val start    = System.nanoTime
    var timeouts = 0
    var warmups  = 0
    while (timeouts == 0 && warmups < 200 &&
           System.nanoTime - start < 300000000L) {
      if (runOnce(1000 + warmups).isEmpty)
        timeouts = 1
      warmups = warmups + 1
    }

    var results = List[(Double, Int, Set[Any])]()
    for (s <- 0 until seeds; if timeouts < 2)
      runOnce(s) match {
        case Some(r) => results  = r :: results
        case None    => timeouts = timeouts + 1
      }

    if (results.isEmpty) {
      Timeout
    } else {
      val answers =
        (for ((_, _, labels) <- results; answer <- op match {
                case Optimal => labels.toList map {
                                  l => instance.score(l) mkString " " }
                case _       => List(labels.size.toString)
              })
         yield answer).toSet
      if (answers.size != 1)
        sys error (instance.name + ": answers differ: " + answers)
      Outcome(Some(median(results map (_._1))), results.size == seeds,
              Some((results map (_._2.toDouble)).sum / results.size),
              Some(answers.head))
    }
  }

  //////////////////////////////////////////////////////////////////////////////

  /** An SMT solver that reads commands from stdin */
  private abstract class Solver(val name : String) {
    def command(instance : Instance) : Seq[String]
    val paretoOption : String
    /** Command needed to optimise soft constraints */
    val softGoal : String
    /** Whether to use the bit-vector encoding of an instance, if there is one */
    val preferBitVectors : Boolean

    private def script(instance : Instance, op : Op) : String = {
      val (constraints, goals) =
        instance.bitVectors match {
          case Some(p) if preferBitVectors => p
          case _ => (instance.constraints, instance.goals)
        }
      "(set-option :produce-models true)\n" +
      "(set-option :opt.priority " +
      (if (op == AllMaximal) paretoOption else "lex") + ")\n" +
      constraints +
      (if (op == AllMaximal) instance.limits.get
       else if (instance.softWeights.isEmpty) goals
       else softGoal)
    }

    def optimumScript(instance : Instance) : String =
      script(instance, Optimal) + "(check-sat)\n(get-objectives)\n"

    /** Run the solver, return the answer and the time in ms. The function
     *  <code>interact</code> communicates with the solver, and returns
     *  <code>None</code> if the solver was stopped. */
    private def withProcess(instance : Instance, limitMillis : Double)
                           (interact : (PrintWriter, BufferedReader) =>
                                       Option[String])
                          : Option[(Double, String)] = {
      val start   = System.nanoTime
      val process = new ProcessBuilder(command(instance) : _*)
                          .redirectErrorStream(true).start()
      val timer   = new Timer(true)
      @volatile var stopped = false
      timer.schedule(new TimerTask {
        def run() : Unit = {
          stopped = true
          process.destroyForcibly()
        }
      }, limitMillis.toLong)
      try {
        val out = new PrintWriter(process.getOutputStream)
        val in  = new BufferedReader(
                    new InputStreamReader(process.getInputStream))
        val res = interact(out, in)
        val ms  = (System.nanoTime - start) / 1e6
        if (stopped) None else (res map { r => (ms, r) })
      } catch {
        case _ : IOException if stopped => None
      } finally {
        timer.cancel()
        process.destroyForcibly()
      }
    }

    private def optimum(instance : Instance, limitMillis : Double) =
      withProcess(instance, limitMillis) { (out, in) =>
        out print optimumScript(instance)
        out.close()
        val output  =
          Iterator.continually(in.readLine).takeWhile(_ != null).mkString("\n")
        val start   = output indexOf "(objectives"
        // integers, or bit-vectors like (_ bv42 8)
        val value   = """\s(?:\(_ bv)?(\d+)(?: \d+\))?\)\s*(?:\n|$)""".r
        val values  =
          (value findAllMatchIn output.substring(start max 0) map {
             m => BigInt(m group 1) }).toList

        if (!(output startsWith "sat") || start < 0 || values.isEmpty)
          if (output == "") None
          else sys error (name + ", " + instance.name + ": " + output)
        else if (instance.softWeights.isEmpty)
          Some(values mkString " ")
        else
          Some((instance.softWeights.sum - values.head).toString)
      }

    /** Enumerate the Pareto optima, by repeated <code>check-sat</code> */
    private def countMaximal(instance : Instance, limitMillis : Double) =
      withProcess(instance, limitMillis) { (out, in) =>
        out print script(instance, AllMaximal)
        def check() : String = {
          out println "(check-sat)"
          out.flush()
          in.readLine
        }
        var num    = 0
        var answer = check()
        while (answer == "sat") {
          num    = num + 1
          answer = check()
        }
        answer match {
          case "unsat" => Some(num.toString)
          case null    => None
          case s       => sys error (name + ", " + instance.name + ": " + s)
        }
      }

    def run(instance : Instance, op : Op, limitMillis : Double) : Outcome = {
      def runOnce = op match {
        case Optimal => optimum(instance, limitMillis)
        case _       => countMaximal(instance, limitMillis)
      }
      val first = runOnce
      val runs  = if (first.isEmpty) List(first)
                  else first :: List.fill(2)(runOnce)
      if (runs exists (_.isEmpty))
        Timeout
      else
        Outcome(Some(median(runs map (_.get._1))), true, None,
                Some(first.get._2))
    }
  }

  private class OptiMathSAT(path : String) extends Solver("optimathsat") {
    // the default engine is much slower for independent sets
    def command(instance : Instance) =
      List(path, "-optimization=true") ++
      (if (instance.softWeights.isEmpty) List()
       else List("-opt.maxsmt_engine=maxres"))
    val paretoOption = "par"
    val softGoal     = "(minimize goal)\n"
    val preferBitVectors = true
  }

  private class Z3(path : String) extends Solver("z3") {
    def command(instance : Instance) = List(path, "-in")
    val paretoOption = "pareto"
    val softGoal     = ""
    val preferBitVectors = false
  }

  //////////////////////////////////////////////////////////////////////////////

  private def fmt(format : String, args : Any*) : String =
    format.formatLocal(java.util.Locale.ROOT, args : _*)

  private def fmtMillis(ms : Double) : String =
    if (ms < 0.995) fmt("%.2f", ms)
    else if (ms < 9.95) fmt("%.1f", ms)
    else fmt("%.0f", ms)

  /** Summarise the outcomes for the instances of a problem; a star says that
   *  some of the runs were stopped */
  private def summary(outcomes : Seq[Outcome]) : String =
    if (outcomes exists (_.millis.isEmpty)) {
      "timeout"
    } else {
      val ms = outcomes map (_.millis.get)
      fmtMillis(ms.min) + " - " + fmtMillis(ms.max) +
      (if (outcomes forall (_.complete)) "" else "*")
    }

  def main(args : Array[String]) : Unit = {
    val options = Set("--optimathsat", "--z3", "--only", "--seeds",
                      "--timeout", "--csv", "--smt-dir")
    if (args.size % 2 != 0 ||
        !(args grouped 2 forall { a => options contains a(0) })) {
      Console.err.println("Options: " + (options mkString " X, ") + " X")
      sys exit 1
    }

    val opts    = (args grouped 2 map { a => a(0) -> a(1) }).toMap
    val seeds   = opts.getOrElse("--seeds", "5").toInt
    val limit   = opts.getOrElse("--timeout", "10").toDouble * 1000
    assert(seeds > 0)

    val solvers =
      ((opts get "--optimathsat").toList map (new OptiMathSAT(_))) ++
      ((opts get "--z3").toList map (new Z3(_)))

    for (dir <- opts get "--smt-dir") {
      new java.io.File(dir).mkdirs()
      for (problem <- problems; seed <- 1 to InstanceNum) {
        val instance = problem(seed)
        val out = new PrintWriter(
                    new java.io.File(dir, instance.name + ".smt2"))
        try {
          out print new OptiMathSAT("").optimumScript(instance)
        } finally {
          out.close
        }
      }
    }

    val csv = (opts get "--csv") map (new PrintWriter(_))
    for (out <- csv)
      out println "instance,problem,solver,millis,complete,calls,answer"

    val columns = List("cached", "greedy") ++ (solvers map (_.name))
    println("Times in ms, for the fastest and the slowest instance")
    println(fmt("%-32s", "problem") +
            (columns map (fmt("%16s", _))).mkString)

    for (problem <- problems) {
      val instances = for (seed <- 1 to InstanceNum) yield problem(seed)
      val name      = instances.head.name stripSuffix "-1"

      for (op <- instances.head.ops;
           if (name + "/" + op.name) contains opts.getOrElse("--only", "")) {
        val outcomes =
          for (instance <- instances) yield {
            val res =
              (for (v <- instance.variants) yield
                 v.name -> runLibrary(instance, v, op, seeds, limit)) ++
              (for (s <- solvers) yield
                 s.name -> s.run(instance, op, limit))

            for (out <- csv; (solver, o) <- res)
              out println (
                List(instance.name, op.name, solver,
                     o.millis map (fmt("%.3f", _)) getOrElse "timeout",
                     o.complete,
                     o.calls map (fmt("%.1f", _)) getOrElse "",
                     o.answer getOrElse "") mkString ",")

            if ((res flatMap (_._2.answer)).toSet.size > 1)
              sys error (instance.name + ": different answers: " + res)
            res.toMap
          }

        println(fmt("%-32s", name + "/" + op.name) +
                (columns map { c =>
                   fmt("%16s", if (outcomes.head contains c)
                                 summary(outcomes map (_(c)))
                               else "-") }).mkString)
        for (out <- csv)
          out.flush
      }
    }

    for (out <- csv)
      out.close
  }

}
