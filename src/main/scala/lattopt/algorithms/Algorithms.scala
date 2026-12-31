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
import lattopt.util.RandomDataSource

import scala.collection.mutable.ArrayBuffer

object Algorithms {

  /**
   * Flag to switch on debugging output
   */
  var debug = false

  /**
   * Enumerate all maximal feasible objects above
   * <code>lowerBound</code>.
   */
  def maximalFeasibleObjects[A <: OptLattice[_, _]]
                            (lattice : A)
                            (lowerBound : lattice.LatticeObject)
                            (implicit randomData : RandomDataSource)
                          : Iterator[lattice.LatticeObject] = {
    assert(lattice isFeasible lowerBound)

    new Iterator[lattice.LatticeObject] {
      import lattice.{LatticeObject => LObject}

      private val incompSolver = new IncomparablesSolver[A, LObject](lattice)
      private var start : Option[LObject] = null

      private def setStart : Unit =
        if (start == null)
          start = incompSolver findIncomparableObject lowerBound

      def hasNext = {
        setStart
        start.isDefined
      }

      def next() = {
        setStart
        val res = maximize(lattice)(start.get)
        start = null
        incompSolver addConstraint res
        res
      }
    }
  }

  /**
   * Compute the meet of all maximal feasible objects above
   * <code>lowerBound</code>.
   */
  def maximalFeasibleObjectMeet[A <: OptLattice[_, _]]
                               (lattice : A)
                               (lowerBound : lattice.LatticeObject)
                               (implicit randomData : RandomDataSource)
                              : lattice.LatticeObject = {
    assert(lattice isFeasible lowerBound)
    import lattice.{LatticeObject => LObject}
    
    val incompSolver = new IncomparablesSolver[A, LObject](lattice)
    var currentMeet  = lattice.top

    if (debug)
      Console.err.println("Initial max feasible object meet: " +
                            lattice.getLabel(currentMeet))

    var cont = (currentMeet != lowerBound)
    while (cont) {
      (incompSolver findIncomparableObject lowerBound) match {
        case Some(start) =>
          maximizeNotAbove(lattice)(start, currentMeet) match {
            case Left(maximal) => {
              currentMeet = lattice.meet(currentMeet, maximal)
              if (debug)
                Console.err.println("New max feasible object meet:     " +
                                      lattice.getLabel(currentMeet))
              incompSolver addConstraint maximal
              cont = (currentMeet != lowerBound)
            }
            case Right(nonMax) => {
              if (debug)
                Console.err.println("Adding new constraint")
              incompSolver addConstraint nonMax
            }
          }
        case None =>
          cont = false
      }
    }

    currentMeet
  }

  /**
   * Compute the maximal feasible objects above
   * <code>lowerBound</code> with maximum score.
   */
  def optimalFeasibleObjects[Label, Score]
                            (lattice : OptLattice[Label, Score])
                            (lowerBound : lattice.LatticeObject)
                            (implicit randomData : RandomDataSource)
                           : Set[lattice.LatticeObject] = {
    assert(lattice isFeasible lowerBound)

    val search =
      new OptimumSearch[Label, Score, lattice.LatticeObject](
                        lattice, lowerBound)
    search.run()
    search.optimalObjects
  }

  /**
   * Anytime version of <code>optimalFeasibleObjects</code>. The search stops
   * when <code>timeoutChecker</code> returns <code>true</code>, or when a
   * predicate of the lattice throws <code>SearchTimeout</code>, and the best
   * objects found so far are returned.
   *
   * If <code>AnytimeResult.isOptimal</code> is <code>true</code>, then the
   * result is the same as for <code>optimalFeasibleObjects</code>. Otherwise,
   * the objects are feasible, above <code>lowerBound</code>, and all have the
   * same score, but they might be neither optimal nor maximal. In this case,
   * the set is only empty if already the feasibility check for
   * <code>lowerBound</code> was stopped using <code>SearchTimeout</code>.
   *
   * <code>timeoutChecker</code> is called before each feasibility check, and
   * regularly in between, and should be cheap. It cannot interrupt predicates
   * that are being evaluated; expensive predicates should therefore check for
   * timeouts as well, and throw <code>SearchTimeout</code>. The lattice can
   * still be used after a timeout.
   */
  def anytimeOptimalFeasibleObjects[Label, Score]
                                   (lattice : OptLattice[Label, Score])
                                   (lowerBound : lattice.LatticeObject,
                                    timeoutChecker : () => Boolean)
                                   (implicit randomData : RandomDataSource)
                                  : AnytimeResult[lattice.LatticeObject] = {
    // This check does not consider <code>timeoutChecker</code>, so that there
    // is always some object that can be returned.
    try {
      assert(lattice isFeasible lowerBound)
    } catch {
      case _ : SearchTimeout => return AnytimeResult(Set(), false)
    }

    val search =
      new OptimumSearch[Label, Score, lattice.LatticeObject](
        new TimeoutLattice[Label, Score, lattice.LatticeObject](
                           lattice, timeoutChecker),
        lowerBound)

    try {
      search.run()
      AnytimeResult(search.optimalObjects, true)
    } catch {
      case _ : SearchTimeout => AnytimeResult(search.bestObjects, false)
    }
  }

  /**
   * The search for optimal objects. The state is kept in a class, so that it
   * can be accessed when the search was stopped by an exception.
   */
  private class OptimumSearch[Label, Score, LObject]
                             (lattice : OptLattice[Label, Score] {
                                          type LatticeObject = LObject
                                        },
                              lowerBound : LObject)
                             (implicit randomData : RandomDataSource) {

    import lattice.{toScore, scoreOrder}

    private val optima = new ArrayBuffer[LObject]
    private var bestScore : Score = toScore(lowerBound)

    /** The last feasible object that was seen, not necessarily maximal */
    private var lastFeasible : LObject = lowerBound

    /** The best maximal objects found so far */
    def optimalObjects : Set[LObject] = optima.toSet

    /**
     * The best objects found so far, also taking into account a maximisation
     * that was not finished.
     */
    def bestObjects : Set[LObject] =
      if (optima.isEmpty || scoreOrder.gt(toScore(lastFeasible), bestScore))
        Set(lastFeasible)
      else
        optimalObjects

    def run() : Unit = {
      val stopCond : (LObject, LObject) => Option[LObject] = {
        (current : LObject, bound : LObject) =>
        lastFeasible = current
        if (scoreOrder.lt(toScore(bound), bestScore))
          Some(bound)
        else
          None
      }

      val incompSolver =
        new IncomparablesSolver[OptLattice[Label, Score], LObject](lattice)

      var start = incompSolver.findIncomparableObject(lowerBound)

      while (start.isDefined) {
        lastFeasible = start.get
        maximizeHelp[lattice.type, LObject](lattice)(start.get, stopCond) match {
          case Left(opt) =>
            scoreOrder.compare(toScore(opt), bestScore) match {
              case n if n < 0 =>
                incompSolver addConstraint opt
              case 0 => {
                optima += opt
                incompSolver addConstraint opt
                if (debug)
                  Console.err.println("New optimum: " + lattice.getLabel(opt))
              }
              case _ => {
                bestScore = toScore(opt)
                if (debug) {
                  Console.err.println("New optimum: " + lattice.getLabel(opt))
                  Console.err.println("New best score: " + bestScore)
                }
                optima.clear()
                optima += opt
                incompSolver addConstraint opt
              }
            }
          case Right(bound) =>
            incompSolver addConstraint bound
        }

        start = incompSolver.findIncomparableObject(lowerBound)
      }
    }
  }

  /**
   * Given a feasible element <code>lowerBound</code>, compute a set
   * <code>S</code> of feasible objects <code>&gt;= lowerBound</code>
   * that are <ol> <li> incomparable to all objects in
   * <code>comps</code>, and</li> <li> <code>S</code> has the property
   * that for every feasible object <code>o &gt;= lowerBound</code>
   * and <code>o</code> is incomparable to the objects in
   * <code>comps</code>, there is an element <code>u in S</code> such
   * that <code>u &lt;= o</code>. </li> </ol>.
   */
  def incomparableFeasibleObjects[A <: OptLattice[_, _]]
                                 (lattice : A)
                                 (lowerBound : lattice.LatticeObject,
                                  comps : Iterable[lattice.LatticeObject])
                               : Iterator[lattice.LatticeObject] = {
    import lattice.{LatticeObject => LObject,
                    latticeOrder => order,
                    incomparableFeasibleObjects => incompFeasibles}

    val compsSorted =
      comps.toList sortBy { obj => estimateIncomparableNum(lattice)(obj) }

    def incompHelp(currentLowerBound : LObject,
                   remComps : List[LObject]) : Iterator[LObject] = {
      remComps match {
        case List() =>
          Iterator single currentLowerBound
        case comp :: otherComps =>
          for (obj1 <- incompFeasibles(currentLowerBound, comp);
               obj2 <- incompHelp(obj1, otherComps))
          yield obj2
      }
    }

    // TODO: filter objects based on previously returned objects

    // objects that are incomparable to a constraint can become greater than
    // the constraint because of later constraints
    incompHelp(lowerBound, compsSorted) filterNot {
      obj => compsSorted exists (order.lteq(_, obj)) }
  }

  /**
   * Given a feasible element <code>lowerBound</code>, compute a set
   * <code>S</code> of feasible objects <code>&gt;= lowerBound</code>
   * that are <ol> <li> incomparable to all objects in
   * <code>comps</code>, and</li> <li> <code>S</code> has the property
   * that for every feasible object <code>o &gt;= lowerBound</code>
   * and <code>o</code> is incomparable to the objects in
   * <code>comps</code>, there is an element <code>u in S</code> such
   * that <code>u &lt;= o</code>. </li> </ol>.
   */
  def incomparableFeasibleObjectsRand[A <: OptLattice[_, _]]
                                 (lattice : A)
                                 (lowerBound : lattice.LatticeObject,
                                  comps : Iterable[lattice.LatticeObject])
                                 (implicit randomData : RandomDataSource)
                               : Iterator[lattice.LatticeObject] = {
    import lattice.{LatticeObject => LObject,
                    latticeOrder => order,
                    incomparableFeasibleObjects => incompFeasibles}

    val compsSorted =
      comps.toList sortBy { obj => estimateIncomparableNum(lattice)(obj) }

//    val compsSorted = (randomData shuffle comps).toList

    def incompHelp(currentLowerBound : LObject,
                   remComps : List[LObject]) : Iterator[LObject] = {
      remComps match {
        case List() =>
          Iterator single currentLowerBound
        case comp :: otherComps =>
          for (obj1 <- randomData.shuffle(
                         incompFeasibles(currentLowerBound,
                                         comp).toList).iterator;
               obj2 <- incompHelp(obj1, otherComps))
          yield obj2
      }
    }

    // TODO: filter objects based on previously returned objects

    // objects that are incomparable to a constraint can become greater than
    // the constraint because of later constraints
    incompHelp(lowerBound, compsSorted) filterNot {
      obj => compsSorted exists (order.lteq(_, obj)) }
  }

  /**
   * Estimate the number of incomparable objects for the given lattice
   * object. This is used to sort objects in
   * <code>incomparableFeasibleObjects</code>
   */
  private def estimateIncomparableNum(lattice : Lattice[_])
                                     (obj : lattice.LatticeObject) : Int =
    lattice match {
      case lattice : DelegatingOptLattice[_, _, _] =>
        estimateIncomparableNum(
          lattice.underlying)(
          obj.asInstanceOf[lattice.underlying.LatticeObject])
      case lattice : ProductLattice[_, _, _, _, _, _] => {
        val (x, y) = obj.asInstanceOf[lattice.LatticeObject]
        estimateIncomparableNum(lattice.a)(x) +
        estimateIncomparableNum(lattice.b)(y)
      }
      case lattice : DependentProductLattice[_, _, _, _, _, _] => {
        val (x, y) = obj.asInstanceOf[lattice.LatticeObject]
        estimateIncomparableNum(lattice.a)(x) +
        estimateIncomparableNum(lattice.bBaseLattice)(
                                y.asInstanceOf[lattice.BBaseObject])
      }
      case lattice : BitSetLattice =>
        lattice.width - obj.asInstanceOf[lattice.LatticeObject].size
      case lattice : IntervalLattice =>
        lattice.estimateIncomparableNum(obj.asInstanceOf[lattice.LatticeObject])
      case lattice : InvertedIntervalLattice =>
        lattice.estimateIncomparableNum(obj.asInstanceOf[lattice.LatticeObject])
    }

  /**
   * Given a feasible object <code>obj</code>, find a maximal feasible
   * object above <code>obj</code>. The provided stopping condition
   * takes as argument the current best object found during maximization,
   * and the discovered upper bound on feasible objects, and can be used
   * to stop the optimization process.
   */
  def maximizeHelp
              [A <: OptLattice[_, _], B]
              (lattice : A)
              (obj : lattice.LatticeObject,
               stoppingCond :
                   (lattice.LatticeObject, lattice.LatticeObject) => Option[B])
              (implicit randomData : RandomDataSource)
             : Either[lattice.LatticeObject, B] = {
    var current    = (lattice feasibleMax obj).get
    var upperBound = lattice.top
    var stepSize   = 0.5

    while (current != upperBound) {
      stoppingCond(current, upperBound) match {
        case Some(v) => return Right(v)
        case None    => // continue
      }

      val next = lattice.intermediate(current, upperBound, stepSize)

      val foundNext =
        (next != current) && {
          (lattice feasibleMax next) match {
            case Some(m) => {
              current = m
              if (stepSize < 0.5)
                stepSize = stepSize * 2.0
              true
            }
            case None => {
              for (newBound <- lattice.oneStepDifference(current, next))
                upperBound = lattice.meet(upperBound, newBound)
              stepSize = stepSize / 2.0
              false
            }
          }
        }

      if (!foundNext) {
        // try to go just one step then
        val it = lattice succ current
        
        var found = false
        while (!found && it.hasNext) {
          val next = it.next()
          if (lattice.latticeOrder.lteq(next, upperBound)) {
            (lattice feasibleMax next) match {
              case Some(m) => {
                current = m
                found = true
              }
              case None => {
                for (newBound <- lattice.oneStepDifference(current, next))
                  upperBound = lattice.meet(upperBound, newBound)
              }
            }
          }
        }

        if (!found)
          upperBound = current
      }
    }

    Left(current)
  }

  /**
   * Given a feasible object <code>obj</code>, find a maximal feasible
   * object above <code>obj</code>.
   */
  def maximize[A <: OptLattice[_, _]]
              (lattice : A)
              (obj : lattice.LatticeObject)
              (implicit randomData : RandomDataSource)
             : lattice.LatticeObject = {
    def stopCond(x : lattice.LatticeObject,
                 y : lattice.LatticeObject) : Option[Unit] = None
    val Left(r) = maximizeHelp(lattice)(obj, stopCond _)
    r
  }

  /**
   * Given a feasible object <code>obj</code>, find a maximal feasible
   * object above <code>obj</code> (<code>Left</code>). Terminate as
   * soon as the optimization discovers an element that is above
   * <code>notAbove</code> and return that element (<code>Right</code>).
   */
  def maximizeNotAbove[A <: OptLattice[_, _]]
                      (lattice : A)
                      (obj : lattice.LatticeObject,
                       notAbove : lattice.LatticeObject)
                      (implicit randomData : RandomDataSource)
                     : Either[lattice.LatticeObject, lattice.LatticeObject] = {
    import lattice.{LatticeObject => LObject}

    val stopCond : (LObject, LObject) => Option[LObject] = {
      (current, bound) =>
        if (lattice.latticeOrder.lteq(notAbove, current))
          Some(current)
        else
          None
    }

    maximizeHelp(lattice)(obj, stopCond)
  }

}
