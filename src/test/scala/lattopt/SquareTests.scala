
package lattopt;

import org.scalacheck.Properties

object SquareTests extends Properties("SquareTests") {

  val latt = PowerSetLattice(0 to 16).
               withScore(_.sum).
               filter { s => !(s exists { x => s contains x*x }) }

  property("max") = {
    implicit val randomData = new SeededRandomDataSource(123)

    val maxFeasible =
      Algorithms.maximalFeasibleObjects(latt)(latt.bottom).toList

    val optima =
      Algorithms.optimalFeasibleObjects(latt)(latt.bottom).toList

    maxFeasible.size == 4 && optima.size == 1
  }

}
