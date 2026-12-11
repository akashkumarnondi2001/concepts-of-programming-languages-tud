package homework.assignment07objectstate

import homework.assignment07objectstate.PatternMatching.*

import scala.language.implicitConversions

class PatternMatchingTest extends munit.FunSuite {
  given Conversion[String, Expr] = s => Id(s)

  /** numbers as objects: Zero, Succ(Zero), … */
  def num(n: Int): Expr = if n == 0 then New("Zero") else New("Succ", num(n - 1))

  /** converts a number object back into an Int */
  def toInt(v: Value, store: Store): Int = classOf(v, store) match
      case "Zero" => 0
      case "Succ" => 1 + toInt(read(store, v.location + 1), store)
      case other  => fail(s"not a number: $other")

  val classes: Classes = Map(
    "Zero"  -> Class(Nil, Map.empty),
    "Succ"  -> Class(List("pred"), Map.empty),
    "Nil"   -> Class(Nil, Map.empty),
    "Cons"  -> Class(List("head", "tail"), Map.empty),
    "Point" -> Class(List("x", "y"), Map.empty),
    "A"     -> Class(Nil, Map.empty),
    "B"     -> Class(Nil, Map.empty),
    "C"     -> Class(Nil, Map.empty),
    "Lib"   -> Class(
      Nil,
      Map(
        "plus" -> Method(
          List("a", "b"),
          Match("a", Case("Zero", Nil, "b"), Case("Succ", List("p"), New("Succ", Call(This, "plus", "p", "b"))))
        ),
        "length" -> Method(
          List("l"),
          Match("l", Case("Nil", Nil, num(0)), Case("Cons", List("h", "t"), New("Succ", Call(This, "length", "t"))))
        ),
        "sum" -> Method(
          List("l"),
          Match(
            "l",
            Case("Cons", List("h", "t"), Call(This, "plus", "h", Call(This, "sum", "t"))),
            Case("Nil", Nil, num(0))
          )
        ),
      )
    ),
  )

  def evalStore(e: Expr): (Value, Store) = interp(e, Ref(-1), Map.empty, Map.empty, classes)

  def evalClass(e: Expr): String =
      val (v, store) = evalStore(e)
      classOf(v, store)

  def evalInt(e: Expr): Int =
      val (v, store) = evalStore(e)
      toInt(v, store)

  val list: Expr = New("Cons", num(1), New("Cons", num(2), New("Cons", num(3), New("Nil"))))

  test("select the case by class") {
    val describe = (e: Expr) =>
      Match(
        e,
        Case("Nil", Nil, New("A")),
        Case("Point", List("a", "b"), New("B")),
        Case("Cons", List("h", "t"), New("C"))
      )
    assertEquals(evalClass(describe(New("Nil"))), "A")
    assertEquals(evalClass(describe(New("Point", New("A"), New("A")))), "B")
    assertEquals(evalClass(describe(list)), "C")
  }

  test("bind the fields in order") {
    assertEquals(evalClass(Match(New("Point", New("A"), New("B")), Case("Point", List("a", "b"), "b"))), "B")
    assertEquals(evalClass(Match(New("Point", New("A"), New("B")), Case("Point", List("a", "b"), "a"))), "A")
  }

  test("field names in the case are independent of the class definition") {
    assertEquals(evalClass(Match(New("Point", New("A"), New("B")), Case("Point", List("y", "x"), "y"))), "A")
  }

  test("first case for the class wins") {
    assertEquals(evalClass(Match(New("Nil"), Case("Nil", Nil, New("A")), Case("Nil", Nil, New("B")))), "A")
  }

  test("no case for the class") {
    intercept[RuntimeException](evalStore(Match(New("Nil"), Case("Point", List("x", "y"), New("A")))))
  }

  test("wrong number of field names") {
    intercept[RuntimeException](evalStore(Match(New("Point", New("A"), New("A")), Case("Point", List("x"), New("A")))))
  }

  test("bound fields shadow outer variables only in the case body") {
    val e = Let("x", New("A"), Seqn2(Match(New("Point", New("B"), New("B")), Case("Point", List("x", "y"), "x")), "x"))
    assertEquals(evalClass(e), "A")
  }

  test("the scrutinee is evaluated once") {
    val (v, store) = evalStore(Match(New("Point", New("A"), New("B")), Case("Point", List("a", "b"), "a")))
    assertEquals(classOf(v, store), "A")
    assertEquals(store.values.count(_ == ObjectHeader("Point")), 1)
  }

  test("recursion with match instead of dynamic dispatch") {
    assertEquals(evalInt(Call(New("Lib"), "plus", num(2), num(3))), 5)
    assertEquals(evalInt(Call(New("Lib"), "length", list)), 3)
    assertEquals(evalInt(Call(New("Lib"), "sum", list)), 6)
    assertEquals(evalInt(Call(New("Lib"), "length", New("Nil"))), 0)
  }

  /** evaluates both expressions, returns the second (there is no Seqn in this language) */
  def Seqn2(first: Expr, second: Expr): Expr = Let("_", first, second)
}
