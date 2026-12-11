package interpreters.memory

import interpreters.memory.Ownership.*

import scala.language.implicitConversions

class OwnershipTest extends munit.FunSuite {
  given Conversion[String, Id] = Id(_)
  given Conversion[Int, Num]   = Num(_)

  val classes: Classes = Map("Point" -> Class(List("x", "y")), "Line" -> Class(List("start", "end")))

  def eval(e: Expr): (Value, Store) = Manual.interp(e, classes)

  test("dealloc removes header and fields, allocate reuses the locations") {
    val (_, s1) = eval(Seqn(Dealloc(New("Point", 1, 2)), New("Point", 3, 4)))
    assertEquals(s1, Map(0 -> ObjectHeader("Point"), 1 -> Num(3), 2 -> Num(4)))
  }

  test("without dealloc, every object stays in the store") {
    var v: Expr = 17
    for i <- 1 to 10 do v = Seqn(New("Point", i, i), v)
    assertEquals(eval(v)._2.size, 30)
  }

  test("with dealloc, a loop runs in constant memory") {
    var v: Expr = 17
    for i <- 1 to 100 do v = Seqn(Dealloc(New("Point", i, i)), v)
    assertEquals(eval(v), (Num(17), Map.empty))
  }

  test("dealloc is shallow: the fields of a line are not freed") {
    val (_, store) = eval(Let("l", New("Line", New("Point", 1, 2), New("Point", 3, 4)), Dealloc("l")))
    assertEquals(store.size, 6) // the two points, the variable l is freed with its scope
  }

  test("dangling reference: a new object reuses the deallocated locations") {
    val e = Let("p", New("Point", 1, 2), Seqn(Dealloc("p"), Let("q", New("Point", 3, 4), GetField("p", "x"))))
    assertEquals(eval(e)._1, Num(3))
  }

  test("double free: deallocating an object through two references fails, the header is gone") {
    val e     = Let("p", New("Point", 1, 2), Let("q", "p", Seqn(Dealloc("p"), Dealloc("q"))))
    val error = intercept[RuntimeException](eval(e))
    assertEquals(error.getMessage, "no object at location 0")
  }

  test("using a deallocated object that was not reused is an error") {
    intercept[RuntimeException](eval(Let("p", New("Point", 1, 2), Seqn(Dealloc("p"), GetField("p", "x")))))
  }

  // ----- destructors, copy constructors, reference counting as a class -----

  // a point is plain; a line deallocates its points
  val owning: Classes = Lifecycle.Rc.classes ++ Map(
    "Point" -> Class(
      List("x", "y"),
      Map("copy" -> Method(List.empty, New("Point", GetField(This, "x"), GetField(This, "y"))))
    ),
    // no copy constructor, no destructor: the defaults
    "Plain" -> Class(List("x", "y")),
    "Line"  -> Class(
      List("start", "end"),
      Map(
        "length"     -> Method(List("scale"), Add(GetField(GetField(This, "end"), "x"), "scale")),
        "destructor" -> Method(List.empty, Seqn(Dealloc(GetField(This, "start")), Dealloc(GetField(This, "end"))))
      )
    )
  )

  def run(e: Expr): (Value, Store) = Lifecycle.interp(e, owning)

  val count: Expr = GetField(GetField("a", "box"), "count")

  test("the object is deallocated when the variable goes out of scope") {
    assertEquals(run(Let("p", New("Point", 1, 2), GetField("p", "x"))), (Num(1), Map.empty))
  }

  test("destructors deallocate nested objects") {
    assertEquals(
      run(Let("l", New("Line", New("Point", 1, 2), New("Point", 3, 4)), GetField(GetField("l", "end"), "y"))),
      (Num(4), Map.empty)
    )
  }

  test("without a copy constructor, returning a variable returns a (default) copy") {
    val (v, store) = run(Let("p", New("Plain", 1, 2), "p"))
    assertEquals(v, Ref(4)) // the copy, allocated while p (0 to 3) is alive
    assertEquals(store.size, 3)
  }

  test("the default destructor drops the fields") {
    val e = Let("l", New("Plain", New("Plain", 1, 2), New("Plain", 3, 4)), GetField(GetField("l", "y"), "x"))
    assertEquals(run(e), (Num(3), Map.empty))
  }

  test("the default copy is deep") {
    val e = Let(
      "l",
      New("Plain", New("Plain", 1, 2), 0),
      Let("m", "l", Seqn(SetField(GetField("m", "x"), "x", 7), GetField(GetField("l", "x"), "x")))
    )
    assertEquals(run(e), (Num(1), Map.empty))
  }

  test("a copy constructor that shares the object brings back dangling references") {
    val sharing = owning + ("Plain" -> Class(List("x", "y"), Map("copy" -> Method(List.empty, This))))
    val error   = intercept[RuntimeException](Lifecycle.interp(
      Let("p", New("Plain", 1, 2), Seqn(Let("q", "p", 0), GetField("p", "x"))),
      sharing
    ))
    assertEquals(error.getMessage, "no object at location 0")
  }

  test("with a copy constructor, the result of a scope is a copy, the variable is dropped") {
    val copying    = owning
    val (v, store) = Lifecycle.interp(Let("q", Let("p", New("Point", 1, 2), "p"), GetField("q", "x")), copying)
    assertEquals((v, store), (Num(1), Map.empty))
    val (v2, store2) = Lifecycle.interp(Let("p", New("Point", 1, 2), "p"), copying)
    assertEquals(v2, Ref(4)) // the copy, allocated while p (0 to 3) is alive
    assertEquals(store2.size, 3)
  }

  test("a place in tail position (after Seqn, in If0) is copied as well") {
    val copying = owning
    val e       = Let("q", Let("p", New("Point", 1, 2), Seqn(0, If0(0, "p", 0))), GetField("q", "y"))
    assertEquals(Lifecycle.interp(e, copying), (Num(2), Map.empty))
  }

  test("without a copy constructor, a copy is deallocated with its scope, the original is intact") {
    assertEquals(run(Let("p", New("Plain", 1, 2), Seqn(Let("q", "p", 0), GetField("p", "x")))), (Num(1), Map.empty))
  }

  test("SetField deallocates the old value") {
    val e = Let(
      "l",
      New("Line", New("Point", 1, 2), New("Point", 3, 4)),
      Seqn(SetField("l", "start", New("Point", 5, 6)), PrintMemory("x", 0))
    )
    var sizes   = List.empty[Int]
    val oldSink = interpreters.oo.MemoryView.sink
    interpreters.oo.MemoryView.sink = snap => sizes = sizes :+ snap.cells.size
    try assertEquals(run(e), (Num(0), Map.empty))
    finally interpreters.oo.MemoryView.sink = oldSink
    assertEquals(sizes, List(3 + 3 + 3 + 1)) // line, two points, variable l
  }

  test("methods: parameters are scoped like variables") {
    assertEquals(
      run(Let("l", New("Line", New("Point", 1, 2), New("Point", 3, 4)), Call("l", "length", 10))),
      (Num(13), Map.empty)
    )
  }

  test("Rc: the copy constructor increments the count, the destructor decrements it") {
    val e = Let("a", Lifecycle.Rc(New("Point", 1, 2)), Add(count, Add(Let("b", "a", count), count)))
    assertEquals(run(e), (Num(1 + 2 + 1), Map.empty))
  }

  test("Rc: the value is freed when the last Rc goes out of scope") {
    val e = Let(
      "a",
      Lifecycle.Rc(New("Point", 1, 2)),
      Seqn(Let("b", "a", Let("c", "b", GetField(Lifecycle.Rc.get("c"), "x"))), GetField(Lifecycle.Rc.get("a"), "y"))
    )
    assertEquals(run(e), (Num(2), Map.empty))
  }

  test("Rc: copies into fields and parameters are counted") {
    val e = Let(
      "a",
      Lifecycle.Rc(New("Point", 1, 2)),
      Let("l", New("Line", "a", "a"), count)
    )
    assertEquals(run(e), (Num(3), Map.empty))
  }

  test("Rc of Rc: deallocating the outer value deallocates the inner one") {
    val e = Let("a", Lifecycle.Rc(New("Point", 1, 2)), Let("o", Lifecycle.Rc("a"), count))
    assertEquals(run(e), (Num(2), Map.empty))
  }

  test("Seqn drops the discarded value") {
    assertEquals(run(Seqn(New("Point", 1, 2), 0)), (Num(0), Map.empty))
  }

  test("Rc: a cycle is never freed") {
    val node: Classes =
      owning + ("Node" -> Class(List("next"), Map("destructor" -> Method(List.empty, SetField(This, "next", 0)))))
    val e = Let(
      "a",
      Lifecycle.Rc(New("Node", 0)),
      Let(
        "b",
        Lifecycle.Rc(New("Node", "a")),
        SetField(Lifecycle.Rc.get("a"), "next", "b")
      )
    )
    val (_, store) = Lifecycle.interp(e, node)
    assert(store.nonEmpty)
    val counts = store.collect { case (loc, ObjectHeader("RcBox")) => store(loc + 1) }
    assertEquals(counts.toSet, Set[Cell](Num(1)))
  }
}
