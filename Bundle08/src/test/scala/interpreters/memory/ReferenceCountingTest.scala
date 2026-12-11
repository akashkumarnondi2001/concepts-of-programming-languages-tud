package interpreters.memory

import interpreters.memory.Ownership.*
import interpreters.memory.Ownership.Lifecycle.{Rc, drop}

import scala.language.implicitConversions

/** Reference counting as a class ([[Lifecycle.Rc]]): objects are shared through `Rc`s,
  * everything else is owned by exactly one variable or field (destructors free fields, copy constructors copy).
  */
class ReferenceCountingTest extends munit.FunSuite {
  given Conversion[String, Id] = id => Id(id)
  given Conversion[Int, Num]   = n => Num(n)

  /** a destructor that drops the given fields by overwriting them */
  def clears(fields: String*): (String, Method) =
    "destructor" -> Method(Nil, fields.map[Expr](f => SetField(This, f, 0)).reduceLeft(Seqn(_, _)))

  /** a copy constructor that copies all fields */
  def copies(className: String, fields: String*): (String, Method) =
    "copy" -> Method(Nil, New(className, fields.map(f => GetField(This, f))*))

  val classes: Classes = Rc.classes ++ Map(
    "Point" -> Class(
      List("x", "y"),
      Map("sum" -> Method(Nil, Add(GetField(This, "x"), GetField(This, "y"))), copies("Point", "x", "y"))
    ),
    "Pair" -> Class(
      List("fst", "snd"),
      Map(
        "swap" -> Method(Nil, New("Pair", GetField(This, "snd"), GetField(This, "fst"))),
        clears("fst", "snd"),
        copies("Pair", "fst", "snd")
      )
    ),
    "Nil" -> Class(
      Nil,
      Map(
        "length" -> Method(Nil, 0),
        "build"  -> Method(List("n"), New("Cons", "n", This)),
        "copy"   -> Method(Nil, New("Nil"))
      )
    ),
    "Cons" -> Class(
      List("head", "tail"),
      Map(
        "length" -> Method(Nil, Add(1, Call(GetField(This, "tail"), "length"))),
        "build"  -> Method(List("n"), New("Cons", "n", This)),
        clears("tail"),
        copies("Cons", "head", "tail")
      )
    ),
    // nodes are shared through Rcs, thus they need no copy constructor
    "Node"   -> Class(List("next"), Map(clears("next"))),
    "Holder" -> Class(
      List("v"),
      Map(
        "me"    -> Method(Nil, This),
        "clear" -> Method(Nil, SetField(This, "v", 0)),
        // returns the old value, while the field no longer owns it
        "take" -> Method(Nil, Let("old", GetField(This, "v"), Seqn(SetField(This, "v", 0), "old"))),
        clears("v"),
        copies("Holder", "v")
      )
    ),
  )

  /** runs the program, drops the result, and returns the result and the remaining store */
  def run(expr: Expr, classes: Classes = classes): (Value, Store) =
      val (v, store) = Lifecycle.interp(expr, classes)
      (v, drop(v, store, classes))

  def assertFreed(expr: Expr, expected: Value)(using munit.Location): Unit =
      val (v, store) = run(expr)
      assertEquals(v, expected)
      assertEquals(store, Map.empty, "everything must be freed after dropping the result")

  /** the counts of all RcBoxes in the store */
  def counts(store: Store): List[Cell] =
    store.toList.sortBy(_._1).collect { case (loc, ObjectHeader("RcBox")) => store(loc + 1) }

  val list: Expr = Call(Call(Call(New("Nil"), "build", 1), "build", 2), "build", 3)

  test("arithmetic and variables") {
    assertFreed(Let("x", 3, Add("x", Add("x", "x"))), Num(9))
  }

  test("objects are freed") {
    assertFreed(Call(New("Point", 1, 2), "sum"), Num(3))
    assertFreed(GetField(GetField(Call(New("Pair", 1, New("Pair", 2, 3)), "swap"), "fst"), "snd"), Num(3))
    assertFreed(Let("l", list, Call("l", "length")), Num(3))
  }

  test("shared objects are counted") {
    val e          = Let("p", Rc(New("Point", 1, 2)), Let("q", "p", New("Pair", "p", "q")))
    val (v, store) = Lifecycle.interp(e, classes)
    // p and q are gone, the two copies in the pair remain
    assertEquals(counts(store), List(Num(2)))
    assertEquals(drop(v, store, classes), Map.empty)
  }

  test("overwritten values are freed") {
    assertFreed(
      Let(
        "p",
        Rc(New("Pair", New("Point", 1, 2), 0)),
        Seqn(SetField(Rc.get("p"), "fst", 3), GetField(Rc.get("p"), "fst"))
      ),
      Num(3)
    )
    // overwriting an Rc decrements the count
    assertFreed(
      Let("a", Rc(New("Point", 1, 2)), Let("h", New("Holder", "a"), Seqn(SetField("h", "v", 0), GetField("h", "v")))),
      Num(0)
    )
  }

  test("freed memory is reused") {
    val (Ref(loc), _) = Lifecycle.interp(Seqn(New("Point", 1, 2), New("Point", 3, 4)), classes): @unchecked
    assertEquals(loc, 0)
  }

  test("cycles leak") {
    val (v, store) = run(Let("n", Rc(New("Node", 0)), Seqn(SetField(Rc.get("n"), "next", "n"), 0)))
    assertEquals(v, Num(0))
    assert(store.nonEmpty)
    assertEquals(counts(store), List(Num(1)))
  }

  // ----- edge cases -----

  test("self assignment") {
    assertFreed(
      Let(
        "h",
        New("Holder", New("Point", 1, 2)),
        Seqn(SetField("h", "v", GetField("h", "v")), GetField(GetField("h", "v"), "x"))
      ),
      Num(1)
    )
    assertFreed(
      Let(
        "a",
        Rc(New("Point", 1, 2)),
        Seqn(Let("h", New("Holder", "a"), SetField("h", "v", GetField("h", "v"))), GetField(Rc.get("a"), "y"))
      ),
      Num(2)
    )
  }

  test("mutating a temporary object") {
    assertFreed(SetField(New("Pair", New("Point", 1, 2), 0), "fst", 5), Num(0))
    assertFreed(GetField(GetField(Call(New("Holder", New("Point", 1, 2)), "me"), "v"), "y"), Num(2))
  }

  test("a method clears a field of its receiver") {
    assertFreed(Let("h", New("Holder", New("Point", 1, 2)), Seqn(Call("h", "clear"), GetField("h", "v"))), Num(0))
    assertFreed(Let("h", New("Holder", New("Holder", 7)), GetField(Call("h", "take"), "v")), Num(7))
  }

  test("returning a field of a temporary receiver") {
    assertFreed(Call(Call(Call(New("Holder", New("Holder", New("Point", 3, 4))), "take"), "take"), "sum"), Num(7))
  }

  test("shadowing frees only the inner variable") {
    val (v, store) = Lifecycle.interp(Let("p", New("Point", 1, 2), Seqn(Let("p", New("Point", 3, 4), 0), "p")), classes)
    // the result is a copy of the outer point
    assertEquals(store.size, 3)
    assertEquals(drop(v, store, classes), Map.empty)
  }

  test("breaking a cycle manually frees it") {
    assertFreed(
      Let("n", Rc(New("Node", 0)), Seqn(SetField(Rc.get("n"), "next", "n"), Seqn(SetField(Rc.get("n"), "next", 0), 1))),
      Num(1)
    )
  }

  test("two-object cycle leaks both objects") {
    val (_, store) = run(
      Let("a", Rc(New("Node", 0)), Let("b", Rc(New("Node", "a")), Seqn(SetField(Rc.get("a"), "next", "b"), 0)))
    )
    assertEquals(counts(store), List(Num(1), Num(1)))
  }

  test("a cycle reachable only from a freed object still leaks") {
    val (_, store) = run(
      Let("n", Rc(New("Node", 0)), Seqn(SetField(Rc.get("n"), "next", "n"), Seqn(New("Holder", "n"), 0)))
    )
    assertEquals(counts(store), List(Num(1)))
  }

  test("dropping a long list") {
    val long = (1 to 50).foldLeft[Expr](New("Nil"))((l, i) => Call(l, "build", i))
    assertFreed(Call(long, "length"), Num(50))
  }

  test("reused memory does not confuse counts") {
    // the second point reuses the locations of the first
    assertFreed(
      Let(
        "a",
        Rc(New("Point", 1, 2)),
        Seqn(
          Let("b", "a", 0),
          Let("q", Rc(New("Point", 3, 4)), Add(Call(Rc.get("q"), "sum"), GetField(Rc.get("a"), "x")))
        )
      ),
      Num(8)
    )
  }
}
