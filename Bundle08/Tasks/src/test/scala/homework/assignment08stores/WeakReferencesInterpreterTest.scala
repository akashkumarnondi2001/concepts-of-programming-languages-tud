package homework.assignment08stores
1111
import homework.assignment08stores.WeakReferences.*
import interpreters.memory.RootedEnv
import interpreters.memory.stores.Store

import scala.language.implicitConversions

class WeakReferencesInterpreterTest extends munit.FunSuite {
  given Conversion[String, Id] = id => Id(id)
  given Conversion[Int, Num]   = n => Num(n)

  val emptyStack: RootedEnv = RootedEnv.empty

  def eval(expr: Expr, storeSize: Int = 1000): Value =
    interp(expr, emptyStack, WeakMarkAndSweep(storeSize))._1

  def evalStore(expr: Expr, storeSize: Int): (Value, Store[Value]) =
    interp(expr, emptyStack, WeakMarkAndSweep(storeSize))

  test("WeakRef refers to the location of the variable") {
    val (res, st) = evalStore(Let("x", 42, WeakRef("x")), 1000)
    assertEquals(res, WeakReference(0))
    assertEquals(st.lookup(0), Num(42))
  }

  test("WeakRef to an unbound identifier is an error") {
    intercept[RuntimeException](eval(WeakRef("x")))
  }

  test("TryDeref on something that is not a weak reference is an error") {
    intercept[RuntimeException](eval(TryDeref(1, 2)))
  }

  test("TryDeref of a live variable") {
    assertEquals(eval(Let("x", 42, Let("w", WeakRef("x"), TryDeref("w", 23)))), Num(42))
  }

  test("TryDeref observes mutation of the variable") {
    assertEquals(eval(Let("x", 1, Let("w", WeakRef("x"), Seqn(SetId("x", 2), TryDeref("w", 0))))), Num(2))
  }

  test("WeakRef outliving its variable is valid until a GC happens") {
    assertEquals(eval(Let("w", Let("x", 42, WeakRef("x")), TryDeref("w", 23))), Num(42))
  }

  test("collected value of a WeakReference is not in the store") {
    val st              = WeakMarkAndSweep(10)
    val (targetLoc, s1) = st.allocate(Num(42), Set.empty)
    val (refLoc, s2)    = s1.allocate(WeakReference(targetLoc), Set.empty)
    val s3              = s2.gc(Set(refLoc))
    assert(!s3.contains(targetLoc), s"weakly referenced location must be collected, but was ${s3.lookup(targetLoc)}")
    assertEquals(s3.lookup(refLoc), WeakReference(targetLoc))
  }

  test("WeakRef does not keep its variable alive") {
    // x: 0, w: 1 → store full; allocating y triggers a GC with only w as root
    assertEquals(eval(Let("w", Let("x", 42, WeakRef("x")), Seqn(Let("y", -1, "y"), TryDeref("w", 23))), 2), Num(23))
  }

  test("weakly referenced variable that is still in scope survives GC") {
    // x: 0, w: 1, y: 2 → store full; allocating z triggers a GC that frees y
    assertEquals(
      eval(Let("x", 42, Let("w", WeakRef("x"), Seqn(Let("y", -1, "y"), Let("z", -1, TryDeref("w", 23))))), 3),
      Num(42)
    )
  }

  test("closures keep weakly referenced variables alive") {
    // the closure environment contains x, so x stays reachable through f
    assertEquals(
      eval(
        Let(
          "f",
          Let("x", 42, Let("w", WeakRef("x"), Fun("d", TryDeref("w", 23)))),
          Seqn(Let("y", -1, "y"), App("f", 0))
        ),
        4
      ),
      Num(42)
    )
  }

  test("GC collects weak reference and referenced value") {
    assertEquals(eval(Seqn(Let("x", 42, Let("w", WeakRef("x"), 0)), Let("y", -1, "y")), 2), Num(-1))
  }

  test("multiple GCs") {
    // first GC when allocating c (frees a, b), second when allocating e (frees c, d)
    assertEquals(
      eval(
        Let(
          "x",
          42,
          Let(
            "w",
            WeakRef("x"),
            Seqn(
              Let("a", 1, Let("b", 2, "b")),
              Seqn(Let("c", 3, Let("d", 4, "d")), Let("e", 5, TryDeref("w", 23)))
            )
          )
        ),
        4
      ),
      Num(42)
    )
  }

  test("TryDeref sees a GC triggered while evaluating the ref expression") {
    assertEquals(eval(Let("w", Let("x", 42, WeakRef("x")), TryDeref(Seqn(Let("y", 0, "y"), "w"), 23)), 2), Num(23))
  }

  test("Fun and Seqn") {
    assertEquals(eval(Let("a", 1, Let("f", Fun("x", Add("x", "a")), Seqn(SetId("a", 2), App("f", 5))))), Num(7))
  }

  test("If0 & SetId") {
    assertEquals(
      eval(
        Let(
          "switch",
          0,
          Let(
            "toggle",
            Fun("dummy", If0("switch", Seqn(SetId("switch", 1), 1), Seqn(SetId("switch", 0), 0))),
            Add(App("toggle", 42), App("toggle", 42))
          )
        )
      ),
      Num(1)
    )
  }

  test("Correct Seqn return value") {
    assertEquals(eval(Let("b", 0, If0(Seqn(SetId("b", 5), "b"), 1, "b"))), Num(5))
  }

  test("left to right evaluation of Add") {
    assertEquals(eval(Let("b", 4, Add("b", Seqn(SetId("b", 5), "b")))), Num(9))
  }
}
