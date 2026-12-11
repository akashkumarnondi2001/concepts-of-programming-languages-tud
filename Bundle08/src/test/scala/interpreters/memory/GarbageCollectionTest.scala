package interpreters.memory

import interpreters.memory.GarbageCollection.*
import interpreters.memory.stores.{MarkAndSweepStore, VirtualMemoryStore}

import scala.language.implicitConversions

class GarbageCollectionTest extends munit.FunSuite {
  given Conversion[String, Id] = id => Id(id)
  given Conversion[Int, Num]   = n => Num(n)

  val classes: Classes = Map(
    "Point"  -> Class(List("x", "y"), Map("sum" -> Method(Nil, Add(GetField(This, "x"), GetField(This, "y"))))),
    "Point3" -> Class(
      List("z"),
      Map("sum" -> Method(Nil, Add(Add(GetField(This, "x"), GetField(This, "y")), GetField(This, "z")))),
      "Point"
    ),
    // a linked list, `Nil` has no fields
    "Nil"  -> Class(Nil, Map("length" -> Method(Nil, 0), "build" -> Method(List("n"), New("Cons", "n", This)))),
    "Cons" -> Class(
      List("head", "tail"),
      Map(
        "length" -> Method(Nil, Add(1, Call(GetField(This, "tail"), "length"))),
        "build"  -> Method(List("n"), New("Cons", "n", This)),
      )
    ),
    "Node" -> Class(List("next"), Map.empty),
    "Pair" -> Class(
      List("fst", "snd"),
      Map(
        "me"   -> Method(Nil, This),
        "pick" -> Method(List("a", "b"), Add(GetField("a", "x"), GetField("b", "y"))),
      )
    ),
  )

  def run(expr: Expr, size: Int = 100): Value =
    interp(expr, MarkAndSweepStore(size, locationsInCell), classes)._1

  test("fields and inherited fields") {
    assertEquals(run(Call(New("Point3", 1, 2, 3), "sum")), Num(6))
    assertEquals(run(GetField(New("Point3", 1, 2, 3), "x")), Num(1))
  }

  test("objects survive gc in a small store") {
    val list = Call(Call(Call(Call(New("Nil"), "build", 1), "build", 2), "build", 3), "build", 4)
    // 5 objects (13 cells), plus parameters and variables, but fewer than allocated in total
    assertEquals(run(Let("l", list, Call("l", "length")), 20), Num(4))
  }

  test("objects stored only via SetId survive gc") {
    val list = Let(
      "l",
      New("Nil"),
      Seqn(SetId("l", Call("l", "build", 1)), Seqn(SetId("l", Call("l", "build", 2)), Call("l", "length")))
    )
    assertEquals(run(list, 12), Num(2))
  }

  test("LetRec allocates the location before evaluating the named expression") {
    assertEquals(run(LetRec("x", Seqn(SetId("x", 5), Add("x", 1)), "x")), Num(6))
    assertEquals(run(If0(Add(1, -1), GetField(New("Point", 7, 8), "y"), 0)), Num(8))
  }

  test("garbage is collected") {
    val (Ref(loc), store) = interp(
      Let("garbage", New("Point", 1, 2), New("Point", 3, 4)),
      MarkAndSweepStore(100, locationsInCell),
      classes
    ): @unchecked
    store.gc(Set(loc)) match {
      case s: VirtualMemoryStore[?] =>
        assertEquals(s.memory.size, 3)
        assertEquals(s.lookup(loc), ObjectHeader("Point", 2))
        assertEquals(s.lookup(loc, 1), Num(3))
        assertEquals(s.lookup(loc, 2), Num(4))
      case other => fail(s"unexpected store $other")
    }
  }

  test("objects are physically consecutive, fragmented free memory is not enough") {
    // 16 locations: live points and variables, with two dead points (3 locations each) in between
    def program(rest: Expr) =
      Let(
        "p",
        New("Point", 1, 2),
        Let(
          "a",
          GetField(New("Point", 3, 4), "x"),
          Let("q", New("Point", 5, 6), Let("b", GetField(New("Point", 7, 8), "y"), rest))
        )
      )
    val classes4 = classes + ("Quad" -> Class(List("a", "b", "c", "d"), Map()))
    // after the gc, 10 locations are free (4 to 6, 12 to 14, 16 to 19), but no 5 consecutive ones
    intercept[RuntimeException](interp(
      program(New("Quad", 0, 0, 0, 0)),
      MarkAndSweepStore(20, locationsInCell, alwaysGc = false),
      classes4
    ))
    // 4 fit into 16 to 19
    assertEquals(
      interp(
        program(GetField(New("Point", 9, 10), "x")),
        MarkAndSweepStore(20, locationsInCell, alwaysGc = false),
        classes4
      )._1,
      Num(9)
    )
  }

  // ----- edge cases: everything below uses tight stores, with gc on every allocation -----

  def assertOutOfMemory(expr: Expr, size: Int)(using munit.Location): Unit =
    intercept[RuntimeException](run(expr, size)): Unit

  test("a temporary field value survives the allocation of the next field") {
    // 3 objects of 3 cells, nothing else
    val nested = New("Pair", New("Point", 1, 2), New("Point", 3, 4))
    assertEquals(run(GetField(GetField(nested, "fst"), "x"), 9), Num(1))
    assertEquals(run(GetField(GetField(nested, "snd"), "y"), 9), Num(4))
    assertOutOfMemory(nested, 8)
  }

  test("the receiver survives, although it is in no variable") {
    // receiver (3) + 2 argument objects (6) + 2 parameters (2)
    val call = Call(New("Pair", 0, 0), "pick", New("Point", 1, 2), New("Point", 3, 4))
    assertEquals(run(call, 11), Num(5))
    assertOutOfMemory(call, 10)
  }

  test("a method returning this") {
    assertEquals(run(GetField(Call(Call(New("Pair", 7, 8), "me"), "me"), "snd"), 3), Num(8))
  }

  test("variables are garbage after their scope") {
    // each let needs 4 locations, the second can reuse the first
    val twoScopes = Seqn(Let("p", New("Point", 1, 2), 0), Let("q", New("Point", 3, 4), Call("q", "sum")))
    assertEquals(run(twoScopes, 4), Num(7))
    // nested scopes keep both alive
    assertOutOfMemory(Let("p", New("Point", 1, 2), Let("q", New("Point", 3, 4), 0)), 7)
  }

  test("objects overwritten by SetId become garbage") {
    // while evaluating the new value, the old one is still referenced by p: 1 + 3 + 3
    val reassign = Let(
      "p",
      New("Point", 1, 2),
      Seqn(SetId("p", New("Point", 3, 4)), Seqn(SetId("p", New("Point", 5, 6)), Call("p", "sum")))
    )
    assertEquals(run(reassign, 7), Num(11))
    assertOutOfMemory(reassign, 6)
  }

  test("shadowed variables stay alive") {
    val shadow = Let("p", New("Point", 1, 2), Add(Let("p", New("Point", 3, 4), GetField("p", "x")), GetField("p", "x")))
    assertEquals(run(shadow, 8), Num(4))
  }

  test("temporary objects of the left operand are garbage while evaluating the right") {
    val sum = Add(Call(New("Point", 1, 2), "sum"), Call(New("Point", 3, 4), "sum"))
    assertEquals(run(sum, 3), Num(10))
  }

  test("LetRec location is a root while evaluating the named expression") {
    assertEquals(
      run(LetRec("p", Seqn(SetId("p", New("Point", 1, 2)), Seqn(New("Point", 0, 0), "p")), GetField("p", "y")), 7),
      Num(2)
    )
  }

  // ----- SetField -----

  test("field mutation is visible through aliases") {
    assertEquals(
      run(Let("p", New("Point", 1, 2), Let("q", "p", Seqn(SetField("q", "x", 5), GetField("p", "x"))))),
      Num(5)
    )
  }

  test("the mutated object survives while evaluating the new value") {
    // pair (3) + point (3), the pair is in no variable
    assertEquals(run(GetField(SetField(New("Pair", 0, 0), "fst", New("Point", 1, 2)), "y"), 6), Num(2))
    assertOutOfMemory(SetField(New("Pair", 0, 0), "fst", New("Point", 1, 2)), 5)
  }

  test("objects overwritten in a field become garbage") {
    // p (1) + pair (3) + old point (3) + new point (3)
    val reassign = Let(
      "p",
      New("Pair", New("Point", 1, 2), 0),
      Seqn(
        SetField("p", "fst", New("Point", 3, 4)),
        Seqn(SetField("p", "fst", New("Point", 5, 6)), Call(GetField("p", "fst"), "sum"))
      )
    )
    assertEquals(run(reassign, 10), Num(11))
    assertOutOfMemory(reassign, 9)
  }

  test("cycles are kept alive while reachable") {
    // pairs as list nodes: fst is the element, snd the next node
    val cycle = Let(
      "a",
      New("Pair", 1, 0),
      Seqn(
        SetField("a", "snd", New("Pair", 2, "a")),
        // only `a` is a variable, the second node is only reachable via the cycle
        Seqn(New("Point", 0, 0), GetField(GetField(GetField(GetField("a", "snd"), "snd"), "snd"), "fst"))
      )
    )
    assertEquals(run(cycle, 10), Num(2))
    assertOutOfMemory(cycle, 9)
  }

  test("unreachable cycles are collected") {
    // each iteration creates a two-node cycle (4 cells) that becomes unreachable when its scope ends
    val cycle: Expr = Let("a", New("Node", 0), Let("b", New("Node", "a"), Seqn(SetField("a", "next", "b"), 0)))
    assertEquals(run(Seqn(cycle, Seqn(cycle, Seqn(cycle, 1))), 6), Num(1))
  }
}
