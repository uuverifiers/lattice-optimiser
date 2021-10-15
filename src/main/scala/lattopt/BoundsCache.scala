package lattopt;

import scala.collection.mutable.ArrayBuffer

object PredicateCache {
  def apply[A <: Lattice[_]]
           (_lattice : A)
           (pred : _lattice.LatticeObject => Either[_lattice.LatticeObject,
                                                    _lattice.LatticeObject]) =
    new PredicateCache[A, _lattice.LatticeObject](_lattice) {
      def predicate(obj : _lattice.LatticeObject) = pred(obj)
    }
}

/**
 * A class for caching the results of a monotonically increasing
 * predicate on some lattice. The class minimises the number of calls
 * to the <code>predicate</code> method by storing bounds on the
 * objects for which the predicate is true/false.
 * 
 * TODO: optimise the class using decision trees.
 */
abstract class PredicateCache[A <: Lattice[_], LObject]
                             (protected val lattice : A) {

  import lattice.{LatticeObject, latticeOrder}

  /**
   * Check whether the predicate is true or false for
   * <code>obj</code>.  If it is true, then return
   * <code>Right(obj2)</code> such that <code>obj2 <= obj</code>, and
   * the predicate evaluates to true for all objects that are at least
   * <code>obj2</code>. If the predicate is false for
   * <code>obj</code>, then return <code>Left(obj3)</code> such that
   * <code>obj <= obj3</code>, and the predicate evaluates to false
   * for all objects that are at most <code>obj3</code>.
   */
  def predicate(obj : LObject) : Either[LObject, LObject]

  private val trueBounds, falseBounds = new ArrayBuffer[LatticeObject]

  def apply(_obj : LObject) : Boolean = {
    val obj = _obj.asInstanceOf[LatticeObject]
    if (trueBounds exists (latticeOrder.lteq(_, obj))) {
      true
    } else if (falseBounds exists (latticeOrder.lteq(obj, _))) {
      false
    } else {
      predicate(_obj) match {
        case Left(obj3) => {
          assert(latticeOrder.lteq(obj, obj3.asInstanceOf[LatticeObject]))
          falseBounds += obj3.asInstanceOf[LatticeObject]
          false
        }
        case Right(obj2) => {
          assert(latticeOrder.lteq(obj2.asInstanceOf[LatticeObject], obj))
          trueBounds += obj2.asInstanceOf[LatticeObject]
          true
        }
      }
    }
  }

}
