package lattopt;

import org.scalacheck.Properties

import scala.collection.immutable.BitSet

object FilteredLatticeTests extends Properties("FilteredLattice") {

  val baseLatt = BitSetLattice(40)

  // Since the filter cache is not thread-safe, do not run multiple
  // tests in parallel with those lattices
  val lattice1 = baseLatt.cachedFilter {
    bv1 =>
    (0 until 20) forall { ind => !bv1(2*ind) || !bv1(2*ind + 1) } }

  val lattice2 = baseLatt.filterObjectsWithBounds {
    obj => {
      val bv1 = baseLatt getLabel obj
      ((0 until 20) indexWhere { ind => bv1(2*ind) && bv1(2*ind + 1) }) match {
        case -1  => Left(obj)
        case ind => Right(BitSet(2*ind, 2*ind + 1).asInstanceOf[baseLatt.LatticeObject])
      }
    }
  }

  val lattice3 = baseLatt.filterWithBounds {
    (bv1, optFeasible, optInfeasible) => {
      ((0 until 20) indexWhere { ind => bv1(2*ind) && bv1(2*ind + 1) }) match {
        case -1  => optFeasible(_ => false)
        case ind => optInfeasible(bv2 => bv2(2*ind) && bv2(2*ind + 1))
      }
    }
  }

  property("maxMeet1") = {
    implicit val randomData = new SeededRandomDataSource(123)

    val result =
      Algorithms.maximalFeasibleObjectMeet(lattice1)(lattice1.bottom)
    val bv1 = lattice1 getLabel result

    bv1.isEmpty
  }

  property("maxMeet2") = {
    implicit val randomData = new SeededRandomDataSource(123)

    val result =
      Algorithms.maximalFeasibleObjectMeet(lattice2)(lattice2.bottom)
    val bv1 = lattice2 getLabel result

    bv1.isEmpty
  }

  property("maxMeet3") = {
    implicit val randomData = new SeededRandomDataSource(123)

    val result =
      Algorithms.maximalFeasibleObjectMeet(lattice3)(lattice3.bottom)
    val bv1 = lattice3 getLabel result

    bv1.isEmpty
  }

}
