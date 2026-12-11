package homework.assignment03functions.part2

import homework.assignment03functions.part2.HigherOrderScala.*

class HigherOrderScalaTest extends munit.FunSuite {


  // --------------------------------------------
  // --- MY CHANGES BELOW THIS LINE ---
  // --------------------------------------------

  // --- Tests for compose ---
  test("compose combines two numeric functions in right-to-left order") {
    val addOne = (x: Int) => x + 1
    val double = (x: Int) => x * 2
    val doubleThenAddOne = compose(addOne, double)

    assertEquals(doubleThenAddOne(5), 11)
  }

  test("compose works across different types (String -> Int -> Boolean)") {
    val isEven = (n: Int) => n % 2 == 0
    val length = (s: String) => s.length
    val hasEvenLength = compose(isEven, length)

    assertEquals(hasEvenLength("Code"), true)
    assertEquals(hasEvenLength("Scala"), false)
  }

  // --- Tests for zipWith ---
  test("zipWith adds corresponding elements of two Int lists") {
    val result = zipWith(List(1, 2, 3), List(10, 20, 30))(_ + _)
    assertEquals(result, List(11, 22, 33))
  }

  test("zipWith repeats strings by counts and stops at the shorter list") {
    val result = zipWith(List("a", "b", "c"), List(1, 2))((s, n) => s * n)
    assertEquals(result, List("a", "bb"))
  }

}
