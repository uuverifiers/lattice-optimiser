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

package lattopt.lattices;

import lattopt.util.RandomDataSource

/**
 * The parent of all lattices. Each lattice has a
 * <code>LatticeObject</code> type, the internal type representing
 * objects of the lattice; and a <code>Label</code> type defining the
 * labels of lattice objects.
 */
trait Lattice[Label] {
  type LatticeObject

  val latticeOrder : PartialOrdering[LatticeObject]
  val top, bottom : LatticeObject

  def join(x: LatticeObject, y: LatticeObject): LatticeObject
  def meet(x: LatticeObject, y: LatticeObject): LatticeObject

  def njoin(objs : LatticeObject*) : LatticeObject =
    if (objs.isEmpty)
      bottom
    else
      objs reduceLeft (join(_, _))

  def nmeet(objs : LatticeObject*) : LatticeObject =
    if (objs.isEmpty)
      top
    else
      objs reduceLeft (meet(_, _))

  /** Compute the direct parents/successors of an object */
  def succ(x: LatticeObject): Iterator[LatticeObject]
  /** Compute the direct children/predecessors of an object */
  def pred(x: LatticeObject): Iterator[LatticeObject]

  /**
   * Randomly pick an element between <code>lower</code> and
   * <code>upper</code>. The <code>position</code> value determines
   * how far the element can be expected to be from <code>lower</code>
   * and <code>upper</code>; for <code>position == 0.0</code>, the
   * returned element will be equal to <code>lower</code>, for
   * <code>position == 1.0</code> it will be equal to
   * <code>upper</code>.
   */
  def intermediate(lower : LatticeObject,
                   upper : LatticeObject,
                   position : Double)
                  (implicit randomData : RandomDataSource)
                : LatticeObject

  /** Map a lattice object to the corresponding foreground object */
  def getLabel(x : LatticeObject) : Label

  /** Number of nodes of this lattice */
  def nodeCount : BigInt

  /** Iterate over the objects (represented via their labels) of this
    * lattice */
  def iterator : Iterator[Label] =
    objectIterator map getLabel

  /** Iterate over the objects of this lattice */
  def objectIterator : Iterator[LatticeObject]

  /** Check whether the lattice is well-defined **/
  protected def sanityCheck : Unit = {
    assert(latticeOrder.gteq(top, bottom))
  }
}

/**
 * The parent of all optimisation lattices. Each optimisation lattice
 * is a lattice, and has in addition a <code>Score</code> type
 * defining the range of the objective function. The monotonically
 * decreasing predicate <code>isFeasible</code> defines which of the
 * objects of the lattice are considered during search and
 * optimisation. It is possible that no object is feasible, which is
 * the case if and only if <code>bottom</code> is infeasible.
 */
trait OptLattice[Label, Score] extends Lattice[Label] {

  /** A total order on scores, which is used for optimization */
  val scoreOrder : Ordering[Score]

  /** Map a lattice object to its score */
  def toScore(x : LatticeObject) : Score

  /** Check whether the given lattice object is feasible */
  def isFeasible(x : LatticeObject) : Boolean
  
  /**
   * If <code>x</code> is feasible, return some object <code>y >=
   * x</code> such that <code>y</code> is feasible as well; otherwise,
   * return <code>None</code>.
   */
  def feasibleMax(x : LatticeObject) : Option[LatticeObject]

  /** Check whether the lattice is well-defined **/
  protected override def sanityCheck : Unit = {
    super.sanityCheck
    assert(scoreOrder.lteq(toScore(bottom), toScore(top)))
  }

  /** Iterate over the feasible objects (represented via their labels)
    * of this lattice */
  def feasibleIterator : Iterator[Label] =
    feasibleObjectIterator map getLabel

  /** Iterate over the feasible objects of this lattice */
  def feasibleObjectIterator : Iterator[LatticeObject]

  //////////////////////////////////////////////////////////////////////////////

  /**
   * Assuming that <code>upper > lower</code>, check whether an object
   * <code>result</code> exists such that <code>lower = meet(upper,
   * result)</code>, and such that, whenever <code>lower <= x</code>
   * but not <code>upper <= x</code>, it holds that <code>x <= result</code>.
   */
  def oneStepDifference(lower : LatticeObject,
                        upper : LatticeObject) : Option[LatticeObject]

  /**
   * Given a feasible element <code>lowerBound</code>, and a non-empty
   * sequence <code>comps</code> of objects <code>&gt;= lowerBound</code>,
   * compute a set <code>S</code> of feasible objects
   * <code>&gt;= lowerBound</code> such that <ol> <li> for every
   * <code>u in S</code> there is some <code>c in comps</code> such that
   * not <code>u &lt;= c</code>, and</li> <li> for every feasible object
   * <code>o &gt;= lowerBound</code> such that not <code>o &lt;= c</code>
   * for all <code>c in comps</code>, there is an element
   * <code>u in S</code> such that <code>u &lt;= o</code>.</li> </ol>
   *
   * This means that objects that are not below any of the <code>comps</code>
   * can be found by calling the method repeatedly, each time with the
   * elements of <code>comps</code> that are still above the new lower bound.
   * It is correct to consider only one element of <code>comps</code>, but
   * taking more elements into account can make <code>S</code> smaller. The
   * order of <code>comps</code> is a hint which elements to consider first.
   */
  def notBelow(lowerBound : LatticeObject,
               comps : Seq[LatticeObject]) : Iterator[LatticeObject]

  /**
   * Given a feasible element <code>lowerBound</code>, compute a set
   * <code>S</code> of feasible objects <code>&gt;= lowerBound</code>
   * that are <ol> <li> incomparable to <code>comp</code>, and</li>
   * <li> <code>S</code> has the property that for every feasible
   * object <code>o &gt;= lowerBound</code> and <code>o</code> is
   * incomparable to <code>comp</code>, there is an element <code>u in
   * S</code> such that <code>u &lt;= o</code>. </li>  </ol>.
   */
  def incomparableFeasibleObjects(lowerBound : LatticeObject,
                                  comp : LatticeObject)
                                : Iterator[LatticeObject] =
    if (latticeOrder.lteq(comp, lowerBound))
      Iterator.empty
    else if (latticeOrder.lteq(lowerBound, comp))
      // an object that is incomparable to comp cannot be above any of the
      // objects that are removed
      notBelow(lowerBound, Seq(comp)) filterNot (latticeOrder.lteq(comp, _))
    else
      Iterator single lowerBound

  //////////////////////////////////////////////////////////////////////////////

  /**
   * Map labels to some new type, updating the <code>getLabel</code>
   * method
   */
  def map[Label1](mapping : Label => Label1) : OptLattice[Label1, Score] =
    new MappedLattice[Label1, Score, LatticeObject, this.type](
                      this, x => mapping(getLabel(x)), x => toScore(x), scoreOrder)

  /**
   * Choose the score of objects as a function of the labels
   */
  def withScore[Score1](mapping : Label => Score1)
                       (implicit scoreOrder : Ordering[Score1])
                      : OptLattice[Label, Score1] =
    new MappedLattice[Label, Score1, LatticeObject, this.type](
                      this, x => getLabel(x), x => mapping(getLabel(x)), scoreOrder)

  /**
   * Choose the score of objects as a function of the previous score
   */
  def mapScore[Score1](mapping : Score => Score1)
                       (implicit scoreOrder : Ordering[Score1])
                      : OptLattice[Label, Score1] =
    new MappedLattice[Label, Score1, LatticeObject, this.type](
                      this, x => getLabel(x), x => mapping(toScore(x)), scoreOrder)

  /**
   * Filter out objects of the lattice by updating the
   * <code>isFeasible</code> method
   */
  def filter(pred : Label => Boolean) : OptLattice[Label, Score] =
    new FilteredLattice(this, pred)

  /**
   * Same as <code>filter</code>. This method is needed to use
   * <code>if</code> in for-comprehensions, starting with Scala 2.12
   */
  def withFilter(pred : Label => Boolean) : OptLattice[Label, Score] =
    filter(pred)

  /**
   * Filter out objects of the lattice by updating the
   * <code>isFeasible</code> method
   */
  def filterObjects(p : LatticeObject => Boolean) : OptLattice[Label, Score] =
    new ObjectFilteredLattice[Label, Score, this.type](this) {
      def filteringPred(x : LatticeObject) : Boolean = p(x)
      sanityCheck
    }

  /**
   * Filter out objects of the lattice by updating the
   * <code>isFeasible</code> method
   */
  def cachedFilter(pred : Label => Boolean) : OptLattice[Label, Score] =
    new CachedFilteredLattice(this, pred)

  /**
   * Filter out objects of the lattice by updating the
   * <code>isFeasible</code> method. This is similar to
   * <code>filterObjects</code>, but it also caches the values given
   * by the predicates, and the predicates can in addition provide
   * upper and lower bounds on feasible/infeasible elements. If
   * <code>pred(obj) == Left(obj2)</code>, then <code>obj <=
   * obj2</code>, and all objects that are at most <code>obj2</code>
   * are feasible. If <code>pred(obj) == Right(obj3)</code>, then
   * <code>obj3 <= obj</code>, and all objects that are at least
   * <code>obj3</code> are infeasible.
   */
  def filterObjectsWithBounds(
        objPred : LatticeObject => Either[LatticeObject, LatticeObject])
      : OptLattice[Label, Score] = {
    new CachedFilteredLatticeWithBounds[Label, Score, this.type](this) {
      def filteringPredBounds(x : LatticeObject) = objPred(x)
      sanityCheck
    }
  }

  /**
   * Filter out objects of the lattice by updating the
   * <code>isFeasible</code> method. This is similar to
   * <code>filter</code>, but it also caches the values given
   * by the predicates, and the predicates can in addition provide
   * upper and lower bounds on feasible/infeasible elements. If
   * <code>bPred(getLabel(obj)) == Left(obj2)</code>, then <code>obj <=
   * obj2</code>, and all objects that are at most <code>obj2</code>
   * are feasible. If <code>bPred(getLabel(obj)) == Right(obj3)</code>, then
   * <code>obj3 <= obj</code>, and all objects that are at least
   * <code>obj3</code> are infeasible. The computation of the bounds can be
   * carried out using the two provided functions, <code>optFeasible</code>
   * and <code>optInfeasible</code>.
   */
  def filterWithBounds(
        bPred : (Label,
                (Label => Boolean) => Left[LatticeObject, LatticeObject],
                (Label => Boolean) => Right[LatticeObject, LatticeObject]) =>
           Either[LatticeObject, LatticeObject])
      : OptLattice[Label, Score] = {
    new CachedFilteredLatticeWithBounds[Label, Score, this.type](this) {
      def filteringPredBounds(x : LatticeObject) = {
        def optFeasible(p : Label => Boolean) : Left[LatticeObject, LatticeObject] = {
          var curBest = x

          var cont = true
          while (cont) {
            val succs = succ(curBest)
            cont = false
            while (succs.hasNext && !cont) {
              val s = succs.next()
              if (p(getLabel(s))) {
                curBest = s
                cont = true
              }
            }
          }

          Left(curBest)
        }

        def optInfeasible(p : Label => Boolean) : Right[LatticeObject, LatticeObject] = {
          var curBest = x

          var cont = true
          while (cont) {
            val preds = pred(curBest)
            cont = false
            while (preds.hasNext && !cont) {
              val s = preds.next()
              if (p(getLabel(s))) {
                curBest = s
                cont = true
              }
            }
          }

          Right(curBest)
        }

        bPred(getLabel(x), optFeasible _, optInfeasible _)
      }

      sanityCheck
    }
  }

  /**
   * Construct the dependent product of a lattice with a function
   * from lattice objects to lattices.
   */
  def flatMap[Label1, Score1]
             (mapping : Label => OptLattice[Label1, Score1])
            : OptLattice[Label1, (Score, Score1)] =
    new DependentProductLattice(this, mapping)

  /**
   * Construct the product of two lattices.
   */
  def *[Label1, Score1] (that : OptLattice[Label1, Score1])
       : OptLattice[(Label, Label1), (Score, Score1)] =
    new ProductLattice(this, that)

}


