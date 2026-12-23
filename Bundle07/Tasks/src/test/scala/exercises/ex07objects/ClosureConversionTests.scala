package exercises.ex07objects
tasj
import interpreters.lambdacalculus.LambdaCalculus.*
import exercises.ex07objects.ClosureConversion.convert
import interpreters.oo.ObjectOrientation as OO

import scala.language.implicitConversions

class ClosureConversionTests extends munit.FunSuite {
  given Conversion[String, Id] = Id(_)

  // decoding of results: helper classes written directly in the OO language
  val helpers: OO.Basic.Classes = Map(
    "Succ" -> OO.Basic.Class(Nil, Map("apply" -> OO.Method(List("n"), OO.Add(OO.Id("n"), OO.Num(1))))),
    "T"    -> OO.Basic.Class(Nil, Map.empty),
    "F"    -> OO.Basic.Class(Nil, Map.empty),
  )

  def run(e: OO.Expr, classes: OO.Basic.Classes): (OO.Value, OO.Store) =
    OO.Basic.interp(e, OO.Ref(-1), Map.empty, Map.empty, helpers ++ classes)

  /** converts a church numeral and counts the applications */
  def toInt(e: Expression): Int =
      val (converted, classes) = convert(e)
      run(OO.Call(OO.Call(converted, "apply", OO.New("Succ")), "apply", OO.Num(0)), classes)._1 match {
        case OO.Num(n) => n
        case other     => fail(s"not a number: $other")
      }

  /** converts a church boolean */
  def toBool(e: Expression): Boolean =
      val (converted, classes) = convert(e)
      run(OO.Call(OO.Call(converted, "apply", OO.New("T")), "apply", OO.New("F")), classes) match {
        case (ref: OO.Ref, store) => OO.classOf(ref, store) == "T"
        case other                => fail(s"not an object: $other")
      }

  def num(n: Int): Expression = Fun("s", Fun("z", (1 to n).foldLeft[Expression]("z")((acc, _) => App("s", acc))))
  val succ: Expression        = Fun("n", Fun("s", Fun("z", App("s", App(App("n", "s"), "z")))))
  val plus: Expression        = Fun("m", Fun("n", Fun("s", Fun("z", App(App("m", "s"), App(App("n", "s"), "z"))))))
  val times: Expression       = Fun("m", Fun("n", Fun("s", App("m", App("n", "s")))))
  val tru: Expression         = Fun("t", Fun("f", "t"))
  val fls: Expression         = Fun("t", Fun("f", "f"))
  val and: Expression         = Fun("a", Fun("b", App(App("a", "b"), "a")))
  val isZero: Expression      = Fun("n", App(App("n", Fun("x", fls)), tru))

  test("identity") {
    assertEquals(toInt(App(Fun("x", "x"), num(3))), 3)
  }
  test("numerals") {
    assertEquals(toInt(num(0)), 0)
    assertEquals(toInt(num(4)), 4)
  }
  test("arithmetic") {
    assertEquals(toInt(App(succ, num(2))), 3)
    assertEquals(toInt(App(App(plus, num(2)), num(3))), 5)
    assertEquals(toInt(App(App(times, num(3)), num(4))), 12)
  }
  test("booleans") {
    assertEquals(toBool(tru), true)
    assertEquals(toBool(App(App(and, tru), fls)), false)
    assertEquals(toBool(App(isZero, num(0))), true)
    assertEquals(toBool(App(isZero, num(2))), false)
  }
  test("shadowing") {
    assertEquals(toInt(App(App(Fun("x", Fun("x", "x")), num(1)), num(2))), 2)
  }
  test("generated classes: free variables become fields") {
    val (converted, classes) = convert(Fun("a", Fun("b", App("a", "b"))))
    assertEquals(converted, OO.New("Lambda0"))
    assertEquals(classes("Lambda0").fields, Nil)
    assertEquals(classes("Lambda1").fields, List("a"))
    assertEquals(
      classes("Lambda1").methods("apply"),
      OO.Method(List("b"), OO.Call(OO.GetField(OO.This, "a"), "apply", OO.Id("b")))
    )
  }
  test("agrees with the lambda calculus interpreter") {
    val programs = List(App(succ, num(2)), App(App(plus, num(1)), num(1)), App(App(times, num(2)), num(3)))
    programs.foreach { p =>
      assertEquals(toInt(p), toInt(interp(p).asInstanceOf[Expression]))
    }
  }
}
