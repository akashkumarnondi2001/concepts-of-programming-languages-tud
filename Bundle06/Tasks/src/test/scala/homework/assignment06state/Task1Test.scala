package homework.assignment06state

import homework.assignment06state.Task1EvalOrder.*
import munit.FunSuite

class Task1Test extends FunSuite {

  import scala.language.implicitConversions

  given Conversion[String, Expr] = id => Id(id)
  given Conversion[Int, Expr]    = n => Num(n)

  test("simple add") {
    val (result, _) = interp(Sub(61, 19))
    assertEquals(result, Num(42))
  }

  test("simple nested add") {
    val (result, _) = interp(Sub(37, Sub(7, 12)))
    assertEquals(result, Num(42))
  }

  test("state change in rhs") {
    val (result, _) = interp(Let("b", 21, Sub("b", Seqn(SetId("b", 44), 2))))
    assertEquals(result, Num(42))
  }

  test("nested state change in rhs") {
    val (result, _) = interp(
      Let(
        "b",
        0,
        Sub(
          "b",
          Sub(
            Seqn(
              SetId("b", 112),
              "b"
            ),
            Seqn(
              SetId("b", 42),
              "b"
            )
          )
        )
      )
    )

    assertEquals(result, Num(42))
  }
}
