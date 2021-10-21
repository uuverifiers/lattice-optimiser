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

  /**
   * Determine the value of the predicate for <code>_obj</code>.
   */
  def apply(_obj : LObject) : Boolean = {
    val obj = _obj.asInstanceOf[LatticeObject]
    if (trueBounds exists (latticeOrder.lteq(_, obj))) {
      true
    } else if (falseBounds exists (latticeOrder.lteq(obj, _))) {
      false
    } else {
      predicate(_obj) match {
        case Left(obj3) => {
          val _obj3 = obj3.asInstanceOf[LatticeObject]
          assert(latticeOrder.lteq(obj, _obj3))
          falseBounds += _obj3
          false
        }
        case Right(obj2) => {
          val _obj2 = obj2.asInstanceOf[LatticeObject]
          assert(latticeOrder.lteq(_obj2, obj))
          trueBounds += _obj2
          true
        }
      }
    }
  }

  /**
   * Determine the value of the predicate for <code>_obj</code>. If
   * the predicate evaluates to <code>false</code>, return some object
   * <code>y >= _obj</code> such that the predicate also evaluates to
   * false for <code>y</code>.
   */
  def upperFalseBound(_obj : LObject) : Option[LObject] = {
    val obj = _obj.asInstanceOf[LatticeObject]
    if (trueBounds exists (latticeOrder.lteq(_, obj))) {
      None
    } else {
      (falseBounds find (latticeOrder.lteq(obj, _))) match {
        case Some(b) =>
          Some(b.asInstanceOf[LObject])
        case None =>
          predicate(_obj) match {
            case Left(obj3) => {
              val _obj3 = obj3.asInstanceOf[LatticeObject]
              assert(latticeOrder.lteq(obj, _obj3))
              falseBounds += _obj3
              Some(obj3)
            }
            case Right(obj2) => {
              val _obj2 = obj2.asInstanceOf[LatticeObject]
              assert(latticeOrder.lteq(_obj2, obj))
              trueBounds += _obj2
              None
            }
          }
      }
    }
  }

}
