package homework.assignment03functions.part2

import homework.assignment03functions.part2.definitions.MFABase.*

import scala.language.implicitConversions

object HigherOrderMFAE {

  // Some implicit conversions you may find helpful
  given symbolToList: Conversion[String, List[String]]     = List(_)
  given faeToList: Conversion[MFAExpr, List[MFAExpr]]      = List(_)
  given symbolToFAE: Conversion[String, MId]               = MId(_)
  given intToFAE: Conversion[Int, MNum]                    = MNum(_)
  given symbolToFAEList: Conversion[String, List[MFAExpr]] = s => faeToList(symbolToFAE(s))

  // example
  val exampleFun: MFun = MFun(List("a", "b"), MAdd("a", "b"))

  // --------------------------------------------
  // --- MY CHANGES BELOW THIS LINE ---
  // --------------------------------------------

  // Function 1: Composes two unary functions f and g into a new function (x => f(g(x))).
  // Demonstrates accepting functions as parameters and returning a newly constructed closure.
  val compose: MFun = MFun(
    List("f", "g"),
    MFun(
      List("x"),
      MApp("f", List(MApp("g", List("x"))))
    )
  )

  // Function 2: Applies a unary function f twice to an argument x (f(f(x))).
  // Demonstrates parameterizing control/computation over an arbitrary function value.
  val applyTwice: MFun = MFun(
    List("f", "x"),
    MApp("f", List(MApp("f", List("x"))))
  )

}
