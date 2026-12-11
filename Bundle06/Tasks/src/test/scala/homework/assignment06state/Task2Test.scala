package homework.assignment06state

import homework.assignment06state.Task2N_Seqn.*
import munit.FunSuite

class Task2Test extends FunSuite {

  import scala.language.implicitConversions

  given Conversion[String, Expr] = id => Id(id)
  given Conversion[Int, Expr]    = n => Num(n)

  test("sample usage") {
    val (result, _) = interp(Seqn(List[Expr](1, 2, 3)))
    assertEquals(result, Num(3))
  }

  // Some tests expect an exception to be thrown.
  // Calling "sys.error(...)" like in the already implemented cases throws the expected "RuntimeException".
  test("error on empty seqn") {
    intercept[Exception] { interp(Seqn(Nil)) }
  }

  test("single expression") {
    val (result, _) = interp(Seqn(List(3)))
    assertEquals(result, Num(3))
  }

  test("many simple expressions last is return value") {
    val (result, _) = interp(Seqn(List(1, 2, 3)))
    assertEquals(result, Num(3))
  }

  test("nested seqn") {
    val (result, _) = interp(Seqn(List(1, Seqn(List(2, 3)))))
    assertEquals(result, Num(3))
  }

  test("propagates side effect from inner seqn (2/3)") {
    val (result, _) = interp(
      Let(
        "b",
        -1,
        Seqn(List[Expr](
          1,
          SetId("b", 42),
          "b"
        ))
      )
    )
    assertEquals(result, Num(42))
  }

  test("interpuates from left to right") {
    val (result, _) = interp(
      Let(
        "b",
        -1,
        Seqn(List[Expr](
          SetId("b", Fun("x", Add("x", 1))),
          SetId("b", App("b", 1)),
          "b"
        ))
      )
    )
    assertEquals(result, Num(2))
  }

  test("does not interpuate last expression more than once") {
    val (result, _) = interp(
      Let(
        "b",
        0,
        Seqn(List[Expr](
          SetId("b", Add("b", 1)),
          SetId("b", Add("b", 1)),
          Seqn(List(
            SetId("b", Add("b", 1)),
            "b"
          ))
        ))
      )
    )
    assertEquals(result, Num(3))
  }
}
