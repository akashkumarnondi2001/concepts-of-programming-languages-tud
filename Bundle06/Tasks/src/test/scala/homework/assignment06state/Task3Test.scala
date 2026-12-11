package homework.assignment06state

import homework.assignment06state.Task3Until0.*
import munit.FunSuite

class Task3Test extends FunSuite {

  import scala.language.implicitConversions

  given Conversion[String, Expr] = id => Id(id)
  given Conversion[Int, Expr]    = n => Num(n)

  test("zero iterations") {
    val (result, _) = interp(
      Let(
        "n",
        42,
        Seqn(
          Until0(0, SetId("n", 0)),
          "n"
        )
      )
    )
    assertEquals(Num(42), result)
  }

  test("sum of 0..4") {
    val (result, _) = interp(
      Let(
        "n",
        0,
        Let(
          "i",
          4,
          Seqn(
            Until0(
              "i",
              Seqn(
                SetId("n", Add("n", "i")),
                SetId("i", Add("i", -1))
              )
            ),
            "n"
          )
        )
      )
    )
    assertEquals(Num(10), result)
  }

  test("side effect in test") {
    val (result, _) = interp(
      Let(
        "d",
        -2,
        Let(
          "n",
          0,
          Let(
            "i",
            4,
            Seqn(
              Until0(
                Seqn(
                  SetId("d", -1),
                  "i"
                ),
                Seqn(
                  SetId("n", Add("n", "i")),
                  SetId("i", Add("i", "d"))
                )
              ),
              "n"
            )
          )
        )
      )
    )
    assertEquals(Num(10), result)
  }

  test("does not assume decrement for test") {
    val (result, _) = interp(
      Let(
        "f",
        1,
        Let(
          "i",
          3,
          Let(
            "res",
            1,
            Seqn(
              Until0(
                "f",
                Seqn(
                  SetId("res", Add("res", "i")),
                  Seqn(
                    SetId("i", Add("i", -1)),
                    If0("i", SetId("f", 0), 0)
                  )
                )
              ),
              "res"
            )
          )
        )
      )
    )
    assertEquals(Num(7), result)
  }
}
