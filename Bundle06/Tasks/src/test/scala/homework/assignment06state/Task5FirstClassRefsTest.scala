package homework.assignment06state

import homework.assignment06state.Task5FirstClassRefs.*
import munit.FunSuite

class Task5FirstClassRefsTest extends FunSuite {

  import scala.language.implicitConversions

  given Conversion[String, Expr] = id => Id(id)
  given Conversion[Int, Expr]    = n => Num(n)

  test("get through reference") {
    val (result, _) = interp(Let("x", 42, GetRef(Ref("x"))))
    assertEquals(result, Num(42))
  }

  test("set through reference changes the variable") {
    val (result, _) = interp(Let("x", 1, Seqn(SetRef(Ref("x"), 42), "x")))
    assertEquals(result, Num(42))
  }

  test("set returns the assigned value") {
    val (result, _) = interp(Let("x", 1, SetRef(Ref("x"), 42)))
    assertEquals(result, Num(42))
  }

  test("references are values") {
    val (result, _) = interp(
      Let(
        "x",
        0,
        Let(
          "r",
          Ref("x"),
          Seqn(SetId("x", 42), GetRef("r"))
        )
      )
    )
    assertEquals(result, Num(42))
  }

  test("reference sees later changes and two references alias") {
    val (result, _) = interp(
      Let(
        "x",
        0,
        Let(
          "r1",
          Ref("x"),
          Let(
            "r2",
            Ref("x"),
            Seqn(SetRef("r1", 42), GetRef("r2"))
          )
        )
      )
    )
    assertEquals(result, Num(42))
  }

  test("pass reference to a call-by-value function") {
    val (result, _) = interp(
      Let(
        "v",
        0,
        Let(
          "f",
          Fun("p", SetRef("p", 5)),
          Seqn(App("f", Ref("v")), "v")
        )
      )
    )
    assertEquals(result, Num(5))
  }

  test("swap via references") {
    val swap = Fun(
      "a",
      Fun(
        "b",
        Let(
          "t",
          GetRef("a"),
          Seqn(SetRef("a", GetRef("b")), SetRef("b", "t"))
        )
      )
    )
    val (result, _) = interp(
      Let(
        "x",
        1,
        Let(
          "y",
          10,
          Seqn(
            App(App(swap, Ref("x")), Ref("y")),
            Add("x", Add("y", Add("y", "y")))
          )
        )
      )
    )
    assertEquals(result, Num(10 + 1 + 1 + 1))
  }

  test("reference escapes the scope of its variable") {
    val (result, _) = interp(
      Let(
        "r",
        Let("x", 41, Ref("x")),
        Seqn(SetRef("r", Add(GetRef("r"), 1)), GetRef("r"))
      )
    )
    assertEquals(result, Num(42))
  }

  test("reference to a reference") {
    val (result, _) = interp(
      Let(
        "x",
        0,
        Let(
          "r",
          Ref("x"),
          Let(
            "rr",
            Ref("r"),
            Seqn(SetRef(GetRef("rr"), 42), "x")
          )
        )
      )
    )
    assertEquals(result, Num(42))
  }

  test("reference expression is evaluated before the value expression") {
    val (result, _) = interp(
      Let(
        "x",
        0,
        Let(
          "y",
          0,
          Let(
            "r",
            Ref("x"),
            Seqn(
              SetRef("r", Seqn(SetId("r", Ref("y")), 42)),
              Add("x", "y")
            )
          )
        )
      )
    )
    assertEquals(result, Num(42))
  }

  test("error on unbound identifier") {
    intercept[Exception] { interp(Ref("x")) }
  }

  test("error on get of non-reference") {
    intercept[Exception] { interp(GetRef(1)) }
  }

  test("error on set of non-reference") {
    intercept[Exception] { interp(Let("x", 1, SetRef("x", 2))) }
  }
}
