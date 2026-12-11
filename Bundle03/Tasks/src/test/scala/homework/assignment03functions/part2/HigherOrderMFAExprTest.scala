package homework.assignment03functions.part2
import scala.language.implicitConversions

import homework.assignment03functions.part2.HigherOrderMFAE.{*, given}
import homework.assignment03functions.part2.definitions.MFABase.*

class HigherOrderMFAExprTest extends munit.FunSuite {

  // example
  test("1") { assertEquals(interpMultiarg(MApp(exampleFun, List(1, 2))), MNum(3)) }
  test("2") { assertEquals(interpMultiarg(MApp(exampleFun, List(40, 2))), MNum(42)) }

  // --------------------------------------------
  // --- MY CHANGES BELOW THIS LINE ---
  // --------------------------------------------

  // Helper unary MFAE functions for testing
  val addOne: MFun = MFun(List("x"), MAdd("x", 1))
  val double: MFun = MFun(List("x"), MAdd("x", "x"))
  val subThree: MFun = MFun(List("x"), MSub("x", 3))

  // --- Tests for compose ---
  test("compose combines addOne and double: (5 * 2) + 1 = 11") {
    val doubleThenAddOne = MApp(compose, List(addOne, double))
    assertEquals(interpMultiarg(MApp(doubleThenAddOne, List(5))), MNum(11))
  }

  test("compose combines double and subThree: (10 - 3) * 2 = 14") {
    val subThreeThenDouble = MApp(compose, List(double, subThree))
    assertEquals(interpMultiarg(MApp(subThreeThenDouble, List(10))), MNum(14))
  }

  // --- Tests for applyTwice ---
  test("applyTwice applies addOne twice to 10 -> 12") {
    assertEquals(interpMultiarg(MApp(applyTwice, List(addOne, 10))), MNum(12))
  }

  test("applyTwice applies double twice to 3 -> 12") {
    assertEquals(interpMultiarg(MApp(applyTwice, List(double, 3))), MNum(12))
  }

}
