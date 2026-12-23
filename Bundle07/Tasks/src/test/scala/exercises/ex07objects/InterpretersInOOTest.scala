package exercises.ex07objects
task
import exercises.ex07objects.InterpretersInOO.{*, given}
import interpreters.oo.ObjectOrientation.*
import interpreters.oo.ObjectOrientation.Basic.*

import scala.language.implicitConversions

class InterpretersInOOTest extends munit.FunSuite {

  // Task 1

  def evalBool(e: Expr): String =
    interp(Call(e, "eval"), Ref(-1), Map.empty, Map.empty, booleanClasses) match
        case (ref: Ref, store) => classOf(ref, store)
        case (other, _)        => fail(s"not a boolean: $other")

  val t: Expr = New("True")
  val f: Expr = New("False")

  test("boolean literals") {
    assertEquals(evalBool(t), "True")
    assertEquals(evalBool(f), "False")
  }
  test("not") {
    assertEquals(evalBool(New("Not", t)), "False")
    assertEquals(evalBool(New("Not", New("Not", t))), "True")
  }
  test("and, or") {
    for (a, av) <- List(t -> true, f -> false); (b, bv) <- List(t -> true, f -> false) do
        assertEquals(evalBool(New("And", a, b)), if av && bv then "True" else "False")
        assertEquals(evalBool(New("Or", a, b)), if av || bv then "True" else "False")
  }
  test("nested") {
    assertEquals(evalBool(New("And", t, New("Or", f, New("Not", t)))), "False")
    assertEquals(evalBool(New("Or", New("And", New("Not", f), t), f)), "True")
    assertEquals(evalBool(New("Not", New("Or", New("And", New("Not", f), t), f))), "False")
  }

  // Task 2

  def evalFlae(e: Expr): Value = interp(Call(e, "eval", New("Nil")), Ref(-1), Map.empty, Map.empty, flaeClasses)._1

  def lit(n: Int): Expr       = New("Lit", n)
  def index(n: Int): Expr     = if n == 0 then New("Zero") else New("Succ", index(n - 1))
  def v(n: Int): Expr         = New("Var", index(n))
  def plus(l: Expr, r: Expr)  = New("Plus", l, r)
  def times(l: Expr, r: Expr) = New("Times", l, r)
  def bind(e: Expr, b: Expr)  = New("Bind", e, b)
  def lam(b: Expr)            = New("Lam", b)
  def ap(f: Expr, a: Expr)    = New("Ap", f, a)

  test("arithmetic") {
    assertEquals(evalFlae(plus(lit(2), lit(3))), Num(5))
    assertEquals(evalFlae(times(plus(lit(2), lit(3)), lit(4))), Num(20))
  }
  test("let") {
    // let x = 5 in x + x
    assertEquals(evalFlae(bind(lit(5), plus(v(0), v(0)))), Num(10))
    // let x = 5 in let y = 2 in x * y
    assertEquals(evalFlae(bind(lit(5), bind(lit(2), times(v(1), v(0))))), Num(10))
    // let x = 5 in let x = 2 in x
    assertEquals(evalFlae(bind(lit(5), bind(lit(2), v(0)))), Num(2))
  }
  test("functions") {
    // (x => x + 1)(41)
    assertEquals(evalFlae(ap(lam(plus(v(0), lit(1))), lit(41))), Num(42))
    // (x => y => x * y)(6)(7)
    assertEquals(evalFlae(ap(ap(lam(lam(times(v(1), v(0)))), lit(6)), lit(7))), Num(42))
  }
  test("closures capture their environment (static scoping)") {
    // let k = 10 in let f = (x => x + k) in let k = 1000 in f(1)
    assertEquals(evalFlae(bind(lit(10), bind(lam(plus(v(0), v(1))), bind(lit(1000), ap(v(1), lit(1)))))), Num(11))
  }
  test("higher-order functions") {
    // let twice = f => x => f(f(x)) in twice(y => y * 3)(2)
    val twice = lam(lam(ap(v(1), ap(v(1), v(0)))))
    assertEquals(evalFlae(bind(twice, ap(ap(v(0), lam(times(v(0), lit(3)))), lit(2)))), Num(18))
  }
  test("unbound variable") {
    intercept[RuntimeException](evalFlae(v(0)))
  }
}
