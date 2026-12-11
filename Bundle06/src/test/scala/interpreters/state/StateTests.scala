package interpreters.state

class StateTests extends munit.FunSuite {

  import State.*
  import Standard.*
  import CallByReference.interp as refInterp

  import scala.language.implicitConversions

  given Conversion[String, Id] = id => Id(id)
  given Conversion[Int, Num]   = n => Num(n)

  test("lecture example") {
    val exp          = Num(42)
    val (res, store) = interp(
      Let(
        "x1",
        5,
        Let("x2", 5, App(Fun("b1", App(Fun("b2", exp), "x2")), "x1"))
      )
    )
    assertEquals(res, exp)
    assertEquals(store, Map(1 -> Num(5), 2 -> Num(5), 3 -> Num(5), 4 -> Num(5)))
  }

  test("all") {

    val (tv1, _) = interp(Let("a", 1, "a"))
    assertEquals(tv1, Num(1))

    val (tv2, _) = interp(
      Let("a", 1, Let("f", Fun("x", Add("x", "a")), Seqn(SetId("a", 2), App("f", 5))))
    )
    assertEquals(tv2, Num(7))

    val (tv3, _) = interp(
      Let(
        "switch",
        0,
        Let(
          "toggle",
          Fun("dummy", If0("switch", Seqn(SetId("switch", 1), 1), Seqn(SetId("switch", 0), 0))),
          Add(App("toggle", 42), App("toggle", 42))
        )
      )
    )
    assertEquals(tv3, Num(1))

    val (tv4, _) = interp(
      Let(
        "switch",
        0,
        Let(
          "toggle",
          Fun("dummy", If0("switch", Seqn(SetId("switch", 1), 1), Seqn(SetId("switch", 0), 0))),
          Add(App("toggle", 42), App("toggle", 42))
        )
      )
    )
    assertEquals(tv4, Num(1))

    val (tv5, ts5) = interp(
      Let("b1", 5, Let("b2", 7, Seqn(SetId("b1", 6), "b2")))
    )
    assertEquals(tv5, Num(7))
    assertEquals(ts5(1), Num(6))

    val (tv6, _) = interp(
      Let("b", 0, If0(Seqn(SetId("b", 5), "b"), 1, "b"))
    )
    assertEquals(tv6, Num(5))

    val (tv7, _) = interp(Let("b", 4, Add("b", Seqn(SetId("b", 5), "b"))))
    assertEquals(tv7, Num(9))

  }

  // call-by-reference functions (ReFun), using the CallByReference interpreter

  test("ReFun mutates identifier argument") {
    val (tv, _) = refInterp(
      Let("fun42", ReFun("x", SetId("x", 42)), Let("n", 23, Seqn(App("fun42", "n"), "n")))
    )
    assertEquals(tv, Num(42))
  }

  test("non-identifier argument can be passed by reference") {
    // The literal 23 is evaluated into a freshly allocated location, which the
    // parameter x then aliases, so SetId can mutate it.
    val (tv, store) =
      refInterp(Let("f", ReFun("x", SetId("x", 42)), App("f", 23)))
    assertEquals(tv, Num(42))
    // location 1 holds the closure, location 2 was allocated for the argument
    assertEquals(store(2), Num(42))
  }

  test("complex argument expression is evaluated and stored in a fresh location") {
    val (tv, store) = refInterp(
      Let(
        "f",
        ReFun("x", "x"),
        Let("n", 1, App("f", Add("n", 0)))
      )
    )
    // the parameter sees the value of Add("n", 0)
    assertEquals(tv, Num(1))
    // n itself (location 2) and the freshly allocated argument (location 3)
    assertEquals(store(2), Num(1))
    assertEquals(store(3), Num(1))
  }

  test("passing a non-identifier by reference does not alias an existing variable") {
    val (tv, store) = refInterp(
      Let(
        "fun99",
        ReFun("x", SetId("x", 99)),
        Let("n", 23, Seqn(App("fun99", Add("n", 0)), "n"))
      )
    )
    // the function mutates only its fresh argument location, not n
    assertEquals(tv, Num(23))
    assertEquals(store(2), Num(23))
    assertEquals(store(3), Num(99))
  }

  test("non-identifier argument gets a fresh location on every application") {
    val (_, store) = refInterp(
      Let(
        "fun99",
        ReFun("x", SetId("x", 99)),
        Seqn(App("fun99", 1), App("fun99", 2))
      )
    )
    // location 1 is the closure, 2 and 3 are the two argument locations
    assertEquals(store(2), Num(99))
    assertEquals(store(3), Num(99))
  }
}
